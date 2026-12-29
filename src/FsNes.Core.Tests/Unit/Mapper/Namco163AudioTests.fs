module FsNes.Core.Tests.Unit.Mapper.Namco163AudioTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 出典: https://www.nesdev.org/wiki/Namco_163_audio 。15 CPU サイクルごとに 1 ch を更新し、出力は (sample-8)*volume

/// ch8 だけを鳴らす状態。波形は sample(j)=j&0xF、freq=0x10000 / len=64 / offset=0 / volume=1
let private craftedSingleChannel () : Namco163AudioFull =
    let ram = Array.zeroCreate<byte> 128

    for k in 0..31 do
        ram.[k] <- byte ((((2 * k + 1) &&& 0xF) <<< 4) ||| ((2 * k) &&& 0xF))

    ram.[0x78] <- 0x00uy // freqLo
    ram.[0x7A] <- 0x00uy // freqMid
    ram.[0x7C] <- 0xC1uy // freqHi=1(→freq=0x10000) + len bits: 256-(0xC1&0xFC)=256-0xC0=64
    ram.[0x7E] <- 0x00uy // waveAddr offset=0
    ram.[0x7F] <- 0x01uy // volume=1 + C=0(count=1)

    { SoundRam = ram
      SoundAddr = 0uy
      AutoInc = false
      UpdateChannel = 7 // ch8 を次に更新
      UpdateTimer = 1 // 次の1 tick で更新発火
      ChannelOut = Array.zeroCreate 8
      SoundDisable = false }

[<Fact>]
let ``addr port auto-inc: 連続 write が $00 から昇順に格納・addr++`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy // addr=$00 + auto-inc(bit7)
    a.WriteData 0x11uy // ram[$00]=0x11, addr→$01
    a.WriteData 0x22uy // ram[$01]=0x22, addr→$02
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x00] |> should equal 0x11uy
    snap.SoundRam.[0x01] |> should equal 0x22uy
    snap.SoundAddr |> should equal 0x02uy

[<Fact>]
let ``addr port auto-inc 無効: 同 addr に上書き（addr 不変）`` () =
    let a = Namco163Audio()
    a.SetAddr 0x05uy // addr=$05・auto-inc なし
    a.WriteData 0xAAuy
    a.WriteData 0xBBuy // 同じ $05 に上書き
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x05] |> should equal 0xBBuy
    snap.SoundAddr |> should equal 0x05uy

[<Fact>]
let ``data read: auto-inc で addr++・値を返す`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy // auto-inc
    a.WriteData 0x37uy // ram[$00]=0x37, addr→$01
    a.SetAddr 0x80uy // addr を $00 に戻す（auto-inc 維持）
    a.ReadData() |> should equal 0x37uy // ram[$00]
    a.FullSnapshot().SoundAddr |> should equal 0x01uy // read で addr++

[<Fact>]
let ``addr port は $7F で停止（wrap しない）`` () =
    let a = Namco163Audio()
    a.SetAddr 0xFFuy // addr=$7F + auto-inc
    a.WriteData 0x99uy // ram[$7F]=0x99, addr は $7F 停止（wrap なし）
    a.WriteData 0xAAuy // ram[$7F]=0xAA（同じ $7F・停止）
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x7F] |> should equal 0xAAuy
    snap.SoundAddr |> should equal 0x7Fuy

[<Fact>]
let ``PeekData は auto-inc しない（デバッガ用・副作用なし）`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy
    a.WriteData 0x5Auy // ram[$00]=0x5A, addr→$01
    a.SetAddr 0x80uy // addr=$00
    a.PeekData() |> should equal 0x5Auy
    a.FullSnapshot().SoundAddr |> should equal 0x00uy // Peek は addr 不変

[<Fact>]
let ``ch8 更新: 15cyc 待たず UpdateTimer=1 で1 tick 発火し out=(sample-8)*vol`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // timer 1→0→更新
    let snap = a.FullSnapshot()
    // phase=0x10000 → sample=wave[1]=1。out=(1-8)*1=-7
    snap.ChannelOut.[7] |> should equal -7
    // phase の書き戻し: $7D が上位、$7B が中位
    snap.SoundRam.[0x7D] |> should equal 0x01uy
    snap.SoundRam.[0x7B] |> should equal 0x00uy

[<Fact>]
let ``ch8 更新: 2 回目の更新で sample が1つ進む`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // 更新1: out=-7 / phase=0x10000

    for _ in 1..15 do
        a.TickCpuCycle()

    // phase=0x20000 → sample=wave[2]=2。out=(2-8)*1=-6
    a.FullSnapshot().ChannelOut.[7] |> should equal -6

[<Fact>]
let ``sound disable(true) は Level=0（active ch あっても無音）`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // ch8 更新（out=-7）
    a.Level |> should not' (equal 0) // disable 前は非0
    a.SetSoundDisable true
    a.Level |> should equal 0 // disable で 0

[<Fact>]
let ``active数 2 で全 ch の音量が 0 なら Level は 0`` () =
    let ram = Array.zeroCreate<byte> 128
    ram.[0x7F] <- 0x10uy // C=1 → count=2（ch8+ch7 有効・ch8 vol=0）

    let full: Namco163AudioFull =
        { SoundRam = ram
          SoundAddr = 0uy
          AutoInc = false
          UpdateChannel = 7
          UpdateTimer = 1
          ChannelOut = Array.zeroCreate 8
          SoundDisable = false }

    let a = Namco163Audio()
    a.Restore full

    for _ in 1..30 do
        a.TickCpuCycle()

    a.Level |> should equal 0 // 全 ch vol=0 → 和0÷2=0

[<Fact>]
let ``FullSnapshot/Restore は全フィールドを往復する`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())

    for _ in 1..20 do
        a.TickCpuCycle()

    let snap = a.FullSnapshot()
    let b = Namco163Audio()
    b.Restore snap
    b.FullSnapshot() |> should equal snap

[<Fact>]
let ``空の配列を Restore しても落ちず、長さは 128 / 8 のまま`` () =
    let a = Namco163Audio()

    a.Restore
        { a.FullSnapshot() with
            SoundRam = [||]
            ChannelOut = [||] }

    let s = a.FullSnapshot()
    s.SoundRam.Length |> should equal 128
    s.ChannelOut.Length |> should equal 8

/// 1 サイクルずつ進めて、更新のたびに音量も出す素朴な形。
type private PlainNamco163(ram: byte[]) =
    let out = Array.zeroCreate<int> 8
    let mutable timer = 15
    let mutable channel = 7
    let mutable level = 0

    member _.Ram = ram
    member _.Out = out
    member _.Timer = timer
    member _.Channel = channel
    member _.Level = level

    member _.Tick() =
        timer <- timer - 1

        if timer = 0 then
            timer <- 15
            let count = 1 + ((int ram.[0x7F] >>> 4) &&& 7)

            if channel < 8 - count then
                channel <- 7

            let at = 0x40 + channel * 8
            let word lo mid hi = lo + mid * 0x100 + hi * 0x10000

            let freq = word (int ram.[at]) (int ram.[at + 2]) (int ram.[at + 4] &&& 3)

            let phase = word (int ram.[at + 1]) (int ram.[at + 3]) (int ram.[at + 5])
            let phase = (phase + freq) % ((256 - (int ram.[at + 4] &&& 0xFC)) * 0x10000)
            let a = (phase / 0x10000 + int ram.[at + 6]) % 256
            let sample = (int ram.[a / 2] >>> (a % 2 * 4)) &&& 0xF
            out.[channel] <- (sample - 8) * (int ram.[at + 7] &&& 0xF)
            ram.[at + 1] <- byte phase
            ram.[at + 3] <- byte (phase >>> 8)
            ram.[at + 5] <- byte (phase >>> 16)
            channel <- if channel = 8 - count then 7 else channel - 1
            level <- int (System.Math.Round(float (Array.sum out.[8 - count ..]) / float count))

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
let ``まとめて進めても、途中で書き換えても、1 サイクルずつの素朴な形と同じ`` (seed: int) =
    let rng = System.Random seed
    let ram = Array.zeroCreate<byte> 128
    rng.NextBytes ram
    let plain = PlainNamco163(Array.copy ram)
    let a = Namco163Audio()
    a.Restore { a.FullSnapshot() with SoundRam = ram }
    let mutable lateCount = 0

    for _ in 1..20000 do
        let cycles =
            match rng.Next 4 with
            | 0 -> rng.Next 3
            | 1 -> 14 + rng.Next 3
            | _ -> rng.Next 60

        for _ in 1..cycles do
            plain.Tick()

        a.Advance cycles

        if rng.Next 3 = 0 then
            let at = if rng.Next 3 = 0 then 0x7F else rng.Next 128
            let value = byte (rng.Next 256)

            if at = 0x7F && (value ^^^ plain.Ram.[at]) &&& 0x70uy <> 0uy then
                lateCount <- lateCount + 1

            plain.Ram.[at] <- value
            a.SetAddr(byte at)
            a.WriteData value

        if rng.Next 2 = 0 then
            Assert.Equal(plain.Level, a.Level)

        let snap = a.FullSnapshot()
        Assert.Equal<byte[]>(plain.Ram, snap.SoundRam)
        Assert.Equal<int[]>(plain.Out, snap.ChannelOut)
        Assert.Equal(plain.Timer, snap.UpdateTimer)
        Assert.Equal(plain.Channel, snap.UpdateChannel)

    Assert.True(lateCount > 1000, $"{lateCount}")

[<Fact>]
let ``位相が波の長さちょうどになったら 0 に戻る`` () =
    let full = craftedSingleChannel ()
    full.SoundRam.[0x7D] <- 0x3Fuy
    let a = Namco163Audio()
    a.Restore full
    a.Advance 1
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x7D] |> should equal 0x00uy
    snap.ChannelOut.[7] |> should equal -8

[<Fact>]
let ``読み込んだ直後の音量は、読み込んだチャンネルの出力から出る`` () =
    let full = craftedSingleChannel ()
    full.SoundRam.[0x7F] <- 0x11uy
    let a = Namco163Audio()

    a.Restore
        { full with
            ChannelOut = [| 90; 90; 90; 90; 90; 90; 10; 30 |] }

    a.Level |> should equal 20

[<Theory>]
[<InlineData(0)>]
[<InlineData(-3)>]
[<InlineData(40)>]
let ``読み込んだ残りの時間がいくつでも、まとめて進めた結果は 1 サイクルずつと同じ`` (timer: int) =
    for cycles in 0..50 do
        let load () =
            let a = Namco163Audio()

            a.Restore
                { craftedSingleChannel () with
                    UpdateTimer = timer }

            a

        let one, many = load (), load ()

        for _ in 1..cycles do
            one.TickCpuCycle()

        many.Advance cycles
        many.FullSnapshot() |> should equal (one.FullSnapshot())
        many.Level |> should equal one.Level

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
let ``AdvanceThrough: 印の時刻ごとの音量と進んだあとの状態が、1 サイクルずつの素朴な形と同じ`` (seed: int) =
    let rng = System.Random seed
    let ram = Array.zeroCreate<byte> 128
    rng.NextBytes ram
    let plain = PlainNamco163(Array.copy ram)
    let a = Namco163Audio()
    a.Restore { a.FullSnapshot() with SoundRam = ram }
    let mutable muted = false
    let mutable heard = 0

    for _ in 1..4000 do
        let cycles =
            match rng.Next 4 with
            | 0 -> rng.Next 3
            | 1 -> 14 + rng.Next 3
            | 2 -> rng.Next 60
            | _ -> rng.Next 900

        let gap = if rng.Next 3 = 0 then 1 else 41
        let from = rng.Next 3
        let marks = ResizeArray [ for i in 1..from -> -i ]
        let mutable at = 1 + rng.Next gap

        while at <= cycles do
            marks.Add at
            at <- at + max 1 (gap - rng.Next 2)

        let upto = marks.Count
        marks.Add 777
        let expected = marks.ToArray()
        let mutable i = from

        for cycle in 1..cycles do
            plain.Tick()

            if i < upto && marks.[i] = cycle then
                expected.[i] <- if muted then 0 else plain.Level * 7
                heard <- heard + (if expected.[i] <> 0 then 1 else 0)
                i <- i + 1

        let actual = marks.ToArray()
        a.AdvanceThrough(cycles, 7, actual, from, upto)
        Assert.Equal<int[]>(expected, actual)

        let snap = a.FullSnapshot()
        Assert.Equal<byte[]>(plain.Ram, snap.SoundRam)
        Assert.Equal<int[]>(plain.Out, snap.ChannelOut)
        Assert.Equal(plain.Timer, snap.UpdateTimer)
        Assert.Equal(plain.Channel, snap.UpdateChannel)

        if rng.Next 3 <> 0 then
            let at = if rng.Next 3 = 0 then 0x7F else rng.Next 128
            let value = byte (rng.Next 256)
            plain.Ram.[at] <- value
            a.SetAddr(byte at)
            a.WriteData value

        if rng.Next 20 = 0 then
            muted <- not muted
            a.SetSoundDisable muted

    Assert.True(heard > 10000, $"{heard}")
