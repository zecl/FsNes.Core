module FsNes.Core.Tests.Unit.Apu.DmcChannelTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

let private advanceMany (s: DmcChannel.State) (clocks: int) : unit =
    let mutable left = clocks

    while left >= DmcChannel.nextChange s do
        let k = DmcChannel.nextChange s
        DmcChannel.skip s (k - 1)
        DmcChannel.clockTimer s |> ignore
        left <- left - k

    DmcChannel.skip s left

// 出典: https://www.nesdev.org/wiki/APU_DMC

[<Fact>]
let ``4010 は irq enable・loop・rate を設定する`` () =
    let s = DmcChannel.write (DmcChannel.initial ()) 0 0xCFuy // bit7=irq, bit6=loop, idx15
    s.IrqEnabled |> should equal true
    s.Loop |> should equal true
    s.RatePeriod |> should equal 54 // rateTable[15]

[<Fact>]
let ``4011 は 7-bit の output level を直接ロードする`` () =
    let s = DmcChannel.write (DmcChannel.initial ()) 1 0xFFuy
    s.OutputLevel |> should equal 127 // bit6-0 のみ

[<Fact>]
let ``4012 と 4013 は sample address と length を計算する`` () =
    let s =
        (DmcChannel.initial ())
        |> fun s -> DmcChannel.write s 2 0x01uy |> fun s -> DmcChannel.write s 3 0x01uy

    s.StartAddress |> should equal 0xC040 // $C000 + 1*$40
    s.StartLength |> should equal 17 // 1*$10 + 1

[<Fact>]
let ``setEnabled true は残りバイトが無いとき sample を再開する`` () =
    let s =
        { (DmcChannel.initial ()) with
            StartAddress = 0xD000
            StartLength = 32
            BytesRemaining = 0 }

    let s' = DmcChannel.setEnabled s true false
    s'.SampleAddress |> should equal 0xD000
    s'.BytesRemaining |> should equal 32

[<Fact>]
let ``setEnabled false は再生を停止する`` () =
    let s =
        { (DmcChannel.initial ()) with
            Enabled = true
            BytesRemaining = 10 }

    (DmcChannel.setEnabled s false false).BytesRemaining |> should equal 0

// 出典: https://www.nesdev.org/wiki/DMA 。$4015 で始めた DMA は、書き込みが put なら 3、get なら 4 サイクル目に要求を立てる
// どちらも halt は get に揃うので、CPU が失うのはいつも 3 サイクルになる
[<Theory>]
[<InlineData(false, 3)>]
[<InlineData(true, 4)>]
let ``$4015 の再スタートは書き込みの偶奇で 3 / 4 tick 待ってから要求する`` (evenCycle: bool, delay: int) =
    let s =
        { (DmcChannel.initial ()) with
            StartLength = 17
            BytesRemaining = 0 }

    let s = DmcChannel.setEnabled s true evenCycle
    s.BytesRemaining |> should equal 17

    for _ in 1 .. delay - 1 do
        DmcChannel.clockTimer s |> ignore
        DmcChannel.needsByte s |> should equal false

    DmcChannel.clockTimer s |> ignore
    DmcChannel.needsByte s |> should equal true

[<Fact>]
let ``バッファが残っていれば $4015 では取りに行かず、出力ユニットが空けたときに要求する（reload）`` () =
    let s =
        { (DmcChannel.initial ()) with
            StartLength = 17
            BytesRemaining = 0
            SampleBuffer = 0x55
            BitsRemaining = 0
            RateValue = 10 }

    let s = DmcChannel.setEnabled s true true

    for _ in 1..9 do
        DmcChannel.clockTimer s |> ignore
        DmcChannel.needsByte s |> should equal false

    DmcChannel.clockTimer s |> ignore
    s.SampleBuffer |> should equal -1
    DmcChannel.needsByte s |> should equal true

// 出典: https://www.nesdev.org/wiki/APU_DMC の Output unit
[<Fact>]
let ``8 ビット目を鳴らしたときに次のバイトへ移り、鳴るのはその次のクロックから`` () =
    let s =
        { (DmcChannel.initial ()) with
            RatePeriod = 1
            RateValue = 1
            OutputLevel = 64
            ShiftReg = 0b01
            BitsRemaining = 2
            Silence = false
            SampleBuffer = 0xFF
            BytesRemaining = 3 }

    DmcChannel.clockTimer s |> ignore
    (s.OutputLevel, s.SampleBuffer) |> should equal (66, 0xFF)
    DmcChannel.clockTimer s |> ignore
    (s.OutputLevel, s.SampleBuffer) |> should equal (64, -1)
    DmcChannel.needsByte s |> should equal true
    DmcChannel.clockTimer s |> ignore
    s.OutputLevel |> should equal 66

[<Fact>]
let ``provideByte は buffer を満たし address と length を進める`` () =
    let s =
        { (DmcChannel.initial ()) with
            SampleBuffer = -1
            SampleAddress = 0xC000
            BytesRemaining = 2 }

    let s' = DmcChannel.provideByte s 0xABuy
    s'.SampleBuffer |> should equal 0xAB
    s'.SampleAddress |> should equal 0xC001
    s'.BytesRemaining |> should equal 1

[<Fact>]
let ``provideByte は address を FFFF から 8000 へラップする`` () =
    let s =
        { (DmcChannel.initial ()) with
            SampleBuffer = -1
            SampleAddress = 0xFFFF
            BytesRemaining = 2 }

    (DmcChannel.provideByte s 0x00uy).SampleAddress |> should equal 0x8000

[<Fact>]
let ``provideByte は loop がセットのとき start address へループする`` () =
    let s =
        { (DmcChannel.initial ()) with
            SampleBuffer = -1
            SampleAddress = 0xC100
            BytesRemaining = 1
            Loop = true
            StartAddress = 0xC000
            StartLength = 16 }

    let s' = DmcChannel.provideByte s 0x00uy
    s'.BytesRemaining |> should equal 16
    s'.SampleAddress |> should equal 0xC000

[<Fact>]
let ``provideByte は irq enabled かつ非ループのとき終端で IRQ を発生させる`` () =
    let s =
        { (DmcChannel.initial ()) with
            SampleBuffer = -1
            BytesRemaining = 1
            Loop = false
            IrqEnabled = true }

    (DmcChannel.provideByte s 0x00uy).Irq |> should equal true

[<Fact>]
let ``needsByte は buffer が空かつ残りバイトがあるときのみ true`` () =
    DmcChannel.needsByte
        { (DmcChannel.initial ()) with
            SampleBuffer = -1
            BytesRemaining = 4 }
    |> should equal true

    DmcChannel.needsByte
        { (DmcChannel.initial ()) with
            SampleBuffer = 0x10
            BytesRemaining = 4 }
    |> should equal false

let private emptiesAfter (ticks: int) (bytes: int) =
    { (DmcChannel.initial ()) with
        SampleBuffer = 0x55
        BytesRemaining = bytes
        BitsRemaining = 0
        RateValue = ticks }

let private lateDmaAfter (ticks: int) (many: bool) (s: DmcChannel.State) : int =
    if many then
        advanceMany s ticks
    else
        for _ in 1..ticks do
            DmcChannel.clockTimer s |> ignore

    s.SampleBuffer |> should equal -1
    s.LateDma

[<Theory>]
[<InlineData(1, 2)>]
[<InlineData(2, 1)>]
[<InlineData(3, 1)>]
[<InlineData(4, 0)>]
[<InlineData(40, 0)>]
let ``$4015 で止めてからバッファが空くまでのサイクル数で、DMA が全部・1 サイクル・無しに分かれる`` (ticks: int, late: int) =
    for many in [ false; true ] do
        let s = DmcChannel.setEnabled (emptiesAfter ticks 5) false false
        lateDmaAfter ticks many s |> should equal late

[<Fact>]
let ``止める書き込みを繰り返しても、数え直さない`` () =
    let s = DmcChannel.setEnabled (emptiesAfter 4 5) false false
    DmcChannel.clockTimer s |> ignore
    DmcChannel.setEnabled s false false |> ignore
    lateDmaAfter 3 false s |> should equal 0

[<Fact>]
let ``止めたあとに始め直したら、止めたときの DMA は残らない`` () =
    let s = DmcChannel.setEnabled (emptiesAfter 2 5) false false
    s.StartLength <- 17
    DmcChannel.setEnabled s true false |> ignore
    lateDmaAfter 2 false s |> should equal 0

[<Fact>]
let ``取りに行く予定があるときに $4015 で止めても、その DMA は起きる`` () =
    let waiting bytes delay =
        { (DmcChannel.initial ()) with
            BytesRemaining = bytes
            DmaDelay = delay }

    DmcChannel.needsByte (DmcChannel.setEnabled (waiting 5 0) false false)
    |> should equal true

    let loading = DmcChannel.setEnabled (waiting 5 1) false false
    DmcChannel.clockTimer loading |> ignore
    DmcChannel.needsByte loading |> should equal false

[<Theory>]
[<InlineData(2, false, 0)>]
[<InlineData(3, false, 1)>]
[<InlineData(4, false, 0)>]
[<InlineData(3, true, 0)>]
let ``1 バイトの音は、取ったあと 3 サイクル目にバッファが空くと 1 サイクルだけ DMA が始まる`` (ticks: int, loop: bool, late: int) =
    for many in [ false; true ] do
        let s = emptiesAfter ticks 1
        s.SampleBuffer <- -1
        s.Loop <- loop
        s.StartLength <- 1
        DmcChannel.provideByte s 0x55uy |> ignore
        lateDmaAfter ticks many s |> should equal late

// 取った次のサイクルに出力がバッファを見ると、まだ空に見える。8 ビットぶん無音になり、バイトは次に鳴る
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``取った次のサイクルの出力の区切りには間に合わず、バイトはバッファに残る`` (loop: bool) =
    for ticks in [ 1; 2 ] do
        for many in [ false; true ] do
            let s = emptiesAfter ticks 1
            s.SampleBuffer <- -1
            s.Loop <- loop
            s.StartLength <- 1
            DmcChannel.provideByte s 0x55uy |> ignore

            if many then
                advanceMany s ticks
            else
                for _ in 1..ticks do
                    DmcChannel.clockTimer s |> ignore

            s.Silence |> should equal (ticks = 1)
            s.SampleBuffer |> should equal (if ticks = 1 then 0x55 else -1)
            DmcChannel.needsByte s |> should equal (loop && ticks = 2)
            DmcChannel.aborts s |> should equal false

[<Fact>]
let ``1 サイクルの DMA の要求は、次のサイクルには残らない`` () =
    for many in [ false; true ] do
        let s = DmcChannel.setEnabled (emptiesAfter 2 5) false false
        lateDmaAfter 2 many s |> should equal DmcChannel.LateAbort
        DmcChannel.aborts s |> should equal true
        DmcChannel.needsByte s |> should equal false

        if many then
            advanceMany s 1
        else
            DmcChannel.clockTimer s |> ignore

        DmcChannel.aborts s |> should equal false

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``止めたあとの DMA が届けたバイトは、残りを数えず、割り込みも巻き戻しもしない`` (loop: bool) =
    let s = emptiesAfter 1 5
    s.Loop <- loop
    s.IrqEnabled <- true
    s.StartLength <- 17
    DmcChannel.setEnabled s false false |> ignore
    lateDmaAfter 1 false s |> should equal DmcChannel.LateFull
    DmcChannel.provideByte s 0xA5uy |> ignore
    s.SampleBuffer |> should equal 0xA5
    s.LateDma |> should equal 0
    s.BytesRemaining |> should equal 0
    s.Irq |> should equal false
    DmcChannel.needsByte s |> should equal false

[<Fact>]
let ``delta modulation は 1 bit で 2 を加算し 0 bit で 2 を減算する`` () =
    // 出力サイクルの途中。RateValue=1 なので、このクロックで動く
    let up =
        { (DmcChannel.initial ()) with
            RateValue = 1
            BitsRemaining = 8
            Silence = false
            ShiftReg = 0b1
            OutputLevel = 10 }

    (DmcChannel.clockTimer up).OutputLevel |> should equal 12

    let down =
        { (DmcChannel.initial ()) with
            RateValue = 1
            BitsRemaining = 8
            Silence = false
            ShiftReg = 0b0
            OutputLevel = 10 }

    (DmcChannel.clockTimer down).OutputLevel |> should equal 8

[<Fact>]
let ``delta modulation は 0 と 127 でクランプする`` () =
    let high =
        { (DmcChannel.initial ()) with
            RateValue = 1
            BitsRemaining = 8
            Silence = false
            ShiftReg = 0b1
            OutputLevel = 126 }

    (DmcChannel.clockTimer high).OutputLevel |> should equal 126 // 127 を超えない（<=125 のみ +2）

    let low =
        { high with
            ShiftReg = 0b0
            OutputLevel = 1 }

    (DmcChannel.clockTimer low).OutputLevel |> should equal 1 // 0 未満にならない（>=2 のみ -2）
