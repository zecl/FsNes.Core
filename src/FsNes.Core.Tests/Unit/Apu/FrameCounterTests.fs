module FsNes.Core.Tests.Unit.Apu.FrameCounterTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// 出典: https://www.nesdev.org/wiki/APU_Frame_Counter

// tick は state をその場で書き換え、ClockEvent だけを返す
let private tickN (state: FrameCounter.State) (n: int) : FrameCounter.State * FrameCounter.ClockEvent =
    let mutable ev = FrameCounter.noEvent

    for _ in 1..n do
        ev <- FrameCounter.tick state

    state, ev

[<Fact>]
let ``4-step: cycle 7457 は quarter-frame クロック`` () =
    let _, ev = tickN (FrameCounter.initial ()) 7457
    ev.Quarter |> should equal true
    ev.Half |> should equal false
    ev.Irq |> should equal false

[<Fact>]
let ``4-step: cycle 14913 は quarter と half-frame クロック`` () =
    let _, ev = tickN (FrameCounter.initial ()) 14913
    ev.Quarter |> should equal true
    ev.Half |> should equal true
    ev.Irq |> should equal false

[<Fact>]
let ``4-step: cycle 29829 は frame IRQ を設定する`` () =
    let _, ev = tickN (FrameCounter.initial ()) 29829
    ev.Quarter |> should equal true
    ev.Half |> should equal true
    ev.Irq |> should equal true

[<Fact>]
let ``4-step: sequence は cycle 29830 で 0 へラップする`` () =
    let s, _ = tickN (FrameCounter.initial ()) 29830
    s.Cycle |> should equal 0

[<Fact>]
let ``5-step: cycle 29829 で IRQ なし`` () =
    let s5 =
        { (FrameCounter.initial ()) with
            Mode5Step = true }

    let _, ev = tickN s5 29829
    ev.Irq |> should equal false

[<Fact>]
let ``5-step: cycle 37281 は quarter と half-frame クロック`` () =
    let s5 =
        { (FrameCounter.initial ()) with
            Mode5Step = true }

    let _, ev = tickN s5 37281
    ev.Quarter |> should equal true
    ev.Half |> should equal true

[<Fact>]
let ``5-step: sequence は cycle 37282 で 0 へラップする`` () =
    let s5 =
        { (FrameCounter.initial ()) with
            Mode5Step = true }

    let s, _ = tickN s5 37282
    s.Cycle |> should equal 0

[<Fact>]
let ``4017 書き込みは mode と inhibit をラッチし遅延リセットをスケジュールする`` () =
    let s, _ = tickN (FrameCounter.initial ()) 5000
    let s' = FrameCounter.write s 0xC0uy false // bit7=mode5, bit6=inhibit, odd 位相→遅延 3
    s'.Mode5Step |> should equal true
    s'.IrqInhibit |> should equal true
    s'.ResetDelay |> should equal 3
    let s2, _ = tickN s' 3
    s2.Cycle |> should equal 0
    s2.ResetDelay |> should equal 0

[<Fact>]
let ``Apu: frame IRQ は完全な 4-step sequence の後にアサートされる`` () =
    let s = Apu.tickCycles (Apu.initial ()) 29829
    s.FrameIrq |> should equal true
    Apu.irqAsserted s |> should equal true

[<Fact>]
let ``Apu: IRQ inhibit（4017 bit6）は frame IRQ を抑制する`` () =
    let s0 = Apu.writeRegister (Apu.initial ()) 0x4017us 0x40uy
    let s = Apu.tickCycles s0 29833 // リセット遅延 + 1 シーケンス分
    s.FrameIrq |> should equal false
    Apu.irqAsserted s |> should equal false

[<Fact>]
let ``Apu: 5-step mode は frame IRQ を決して発生させない`` () =
    let s0 = Apu.writeRegister (Apu.initial ()) 0x4017us 0x80uy
    let s = Apu.tickCycles s0 40000
    s.FrameIrq |> should equal false

// 奇数回進めたあとが get、偶数回進めたあとが put。旗は読んだ瞬間ではなく、次の get に移るときに消える
[<Theory>]
[<InlineData(29831, 2)>]
[<InlineData(29832, 1)>]
let ``Apu: 4015 を読むと frame IRQ は次の get で消える`` (readAt: int, clearedAfter: int) =
    let s = Apu.tickCycles (Apu.initial ()) readAt

    let isSet () =
        snd (Apu.readStatus s) &&& 0x40uy <> 0uy

    isSet () |> should equal true

    for i in 1..3 do
        Apu.tickCpuCycle s 0 |> ignore
        s.FrameIrq |> should equal (i < clearedAfter)
        isSet () |> should equal (i < clearedAfter)

// 旗は 3 サイクル続けて立て直される。その間に読んでも、最後に立て直したあとは残る。
// 偶奇は $4017 を書くとそろうので、書いてから数える
[<Theory>]
[<InlineData(29828, true)>]
[<InlineData(29829, true)>]
[<InlineData(29830, false)>]
let ``Apu: frame IRQ を立て直す前に 4015 を読んでも、旗は残る`` (readAt: int, kept: bool) =
    let s = Apu.writeRegister (Apu.initial ()) 0x4017us 0uy
    Apu.tickCycles s s.FrameCounter.ResetDelay |> ignore
    s.FrameCounter.Cycle |> should equal 0
    Apu.tickCycles s readAt |> ignore
    Apu.readStatus s |> ignore
    Apu.tickCycles s 2 |> ignore
    s.FrameIrq |> should equal kept

[<Theory>]
[<InlineData(29827, false)>]
[<InlineData(29828, true)>]
[<InlineData(29829, true)>]
[<InlineData(29830, false)>]
let ``Apu: inhibit でも frame IRQ の旗は 2 サイクルだけ立ち、割り込みの線は動かない`` (cycles: int, flag: bool) =
    let s = Apu.initial ()
    s.FrameCounter.IrqInhibit <- true

    for _ in 1..cycles do
        Apu.tickCpuCycle s 0 |> ignore
        Apu.irqAsserted s |> should equal false

    s.FrameIrq |> should equal flag

[<Fact>]
let ``Apu: inhibit の設定は保留中の frame IRQ をクリアする`` () =
    let pending = Apu.tickCycles (Apu.initial ()) 29829
    pending.FrameIrq |> should equal true
    let cleared = Apu.writeRegister pending 0x4017us 0x40uy
    cleared.FrameIrq |> should equal false

[<Fact>]
let ``period は 4step=29830 / 5step=37282`` () =
    FrameCounter.period false |> should equal 29830
    FrameCounter.period true |> should equal 37282

[<Fact>]
let ``stepCount は 4step=4 / 5step=5`` () =
    FrameCounter.stepCount false |> should equal 4
    FrameCounter.stepCount true |> should equal 5

[<Fact>]
let ``currentStep は Cycle と Mode から境界以下を数えて導出`` () =
    let at mode5 cyc =
        FrameCounter.currentStep
            { (FrameCounter.initial ()) with
                Mode5Step = mode5
                Cycle = cyc }

    at false 0 |> should equal 0
    at false 7456 |> should equal 0
    at false 7457 |> should equal 1
    at false 14913 |> should equal 2
    at false 22371 |> should equal 3
    at false 29829 |> should equal 3 // 4step 最終 step（リセット前）
    at true 22371 |> should equal 3
    at true 29829 |> should equal 4 // 5step は 29829 で 4 つ目
    at true 37281 |> should equal 4

[<Fact>]
let ``currentStep は範囲内かつ Cycle 増で単調非減少`` () =
    for mode5 in [ false; true ] do
        let n = FrameCounter.stepCount mode5

        let steps =
            [ for cyc in 0..500 .. FrameCounter.period mode5 ->
                  FrameCounter.currentStep
                      { (FrameCounter.initial ()) with
                          Mode5Step = mode5
                          Cycle = cyc } ]

        steps |> List.forall (fun s -> s >= 0 && s < n) |> should equal true

        steps
        |> List.pairwise
        |> List.forall (fun (a, b) -> b >= a)
        |> should equal true

[<Fact>]
let ``period は tick の reset と一致（period 回で Cycle=0 復帰）`` () =
    for mode5 in [ false; true ] do
        let start =
            { (FrameCounter.initial ()) with
                Mode5Step = mode5 }

        let s, _ = tickN start (FrameCounter.period mode5)
        s.Cycle |> should equal 0

[<Fact>]
let ``currentStep はラップ直前=最終step・ラップ後=0・ResetDelay窓中もCycleどおり（チラつき防止）`` () =
    for mode5 in [ false; true ] do
        let n = FrameCounter.stepCount mode5

        let nearWrap =
            { (FrameCounter.initial ()) with
                Mode5Step = mode5
                Cycle = FrameCounter.period mode5 - 1 }

        FrameCounter.currentStep nearWrap |> should equal (n - 1)

        FrameCounter.currentStep
            { (FrameCounter.initial ()) with
                Mode5Step = mode5
                Cycle = 0 }
        |> should equal 0
    // $4017 を書いたあとの待ちのあいだも、Cycle の値どおり
    FrameCounter.currentStep
        { (FrameCounter.initial ()) with
            Cycle = 14913
            ResetDelay = 3 }
    |> should equal 2

[<Fact>]
let ``4-step: cycle 22371 は quarter-frame クロックだけ`` () =
    let _, ev = tickN (FrameCounter.initial ()) 22371
    ev.Quarter |> should equal true
    ev.Half |> should equal false
