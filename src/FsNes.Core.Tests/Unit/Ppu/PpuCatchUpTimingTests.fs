module FsNes.Core.Tests.Unit.Ppu.PpuCatchUpTimingTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Mapper
open FsNes.Core.Ppu

type private Dot =
    { Scanline: int
      Cycle: int
      Predicted: int }

let private walk (mask: byte) : Dot[] * int[] =
    let ppu = PpuState.create ()
    ppu.Mask <- mask
    let dots = ResizeArray<Dot>()
    let events = ResizeArray<int>()

    for i in 0 .. 3 * 262 * 341 do
        dots.Add(
            { Scanline = ppu.Scanline
              Cycle = ppu.Cycle
              Predicted = PpuTiming.dotsUntilVBlankOrFrame ppu }
        )

        let sl = ppu.Scanline
        let frame = ppu.FrameCount
        PpuTiming.advanceClock ppu |> ignore

        if
            (ppu.Scanline = PpuTiming.VBlankStartLine && sl <> PpuTiming.VBlankStartLine)
            || ppu.FrameCount <> frame
        then
            events.Add(i + 1)

    dots.ToArray(), events.ToArray()

let private check (mask: byte) =
    let dots, events = walk mask
    let mutable next = 0
    let mutable checkedCount = 0

    for i in 0 .. dots.Length - 1 do
        while next < events.Length && events.[next] <= i do
            next <- next + 1

        if next < events.Length then
            let actual = events.[next] - i
            let d = dots.[i]

            if d.Predicted > actual || d.Predicted < actual - 1 || d.Predicted < 1 then
                failwith $"scanline {d.Scanline} cycle {d.Cycle}: 予測 {d.Predicted} / 実際 {actual}"

            checkedCount <- checkedCount + 1

    Assert.True(checkedCount > 2 * 262 * 341)

[<Fact>]
let ``描画なしで、次の VBlank かフレームの境目までのドット数を実際より遅く見積もらない`` () = check 0uy

[<Fact>]
let ``描画ありの奇数フレームの 1 ドット短縮でも、実際より遅く見積もらない`` () =
    check (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable)
    check PpuState.MaskBgEnable
    check PpuState.MaskSprEnable

[<Fact>]
let ``MMC3 の A12 の予定の知らせまでのドット数を、実際より遅く見積もらない`` () =
    let ppu = PpuState.create ()
    ppu.Mask <- PpuState.MaskBgEnable ||| PpuState.MaskSprEnable
    let bus = PpuBus([||], Horizontal)
    let mutable step = 0
    let events = ResizeArray<int>()
    bus.OnScheduledAddress <- fun _ -> events.Add step
    let total = 3 * 262 * 341
    let predicted = Array.zeroCreate<int> total

    for i in 0 .. total - 1 do
        predicted.[i] <- PpuTiming.dotsUntilA12Schedule ppu
        step <- i + 1
        Ppu.step ppu bus |> ignore

    let mutable next = 0
    let mutable exact = 0

    for i in 0 .. total - 1 do
        while next < events.Count && events.[next] <= i do
            next <- next + 1

        if next < events.Count then
            let actual = events.[next] - i

            if predicted.[i] < 1 || predicted.[i] > actual then
                failwith $"{i} ドット目: 予測 {predicted.[i]} / 実際 {actual}"

            if predicted.[i] = actual then
                exact <- exact + 1

    Assert.True(events.Count > 3 * 240 * 3)
    Assert.True(exact > total / 2)

let private a12Ctrls =
    [| for bg in [| 0uy; PpuState.CtrlBgPattern |] do
           for sprite in [| 0uy; PpuState.CtrlSpritePattern |] -> bg ||| sprite |]

let private clocksAfterSwitch (before: byte) (after: byte) (line: int) (dot: int) : struct (int * int * int)[] * int[] =
    let ppu = PpuState.create ()
    ppu.Mask <- PpuState.MaskBgEnable ||| PpuState.MaskSprEnable
    ppu.Ctrl <- before
    ppu.Scanline <- (line + 260) % 262
    let bus = PpuBus([||], Horizontal)
    let irq = Mmc3Irq()
    irq.SetLatch 255uy
    irq.ScheduleReload()
    irq.NotifyAddress 0x0000us
    irq.TickPpuMany 100
    irq.NotifyAddress 0x1000us
    let mutable step = 0
    let clocks = ResizeArray<int>()

    bus.OnScheduledAddress <-
        fun a ->
            let counter = irq.FullSnapshot().Counter
            irq.NotifyAddress a

            if irq.FullSnapshot().Counter <> counter then
                clocks.Add step

    while ppu.Scanline <> line || ppu.Cycle <> dot do
        Ppu.step ppu bus |> ignore
        irq.TickPpu()

    ppu.Ctrl <- after
    clocks.Clear()
    let states = ResizeArray<struct (int * int * int)>()

    for i in 0 .. 200 * PpuTiming.CyclesPerLine do
        if i < 2 * PpuTiming.CyclesPerLine || i % 37 = 0 then
            states.Add(struct (ppu.Scanline, ppu.Cycle, i))

        step <- i + 1
        Ppu.step ppu bus |> ignore
        irq.TickPpu()

    states.ToArray(), clocks.ToArray()

[<Fact>]
let ``MMC3 のカウンタが n 回進むまでのドット数を、パターンの面を切り替えた直後でも遅く見積もらない`` () =
    let ppu = PpuState.create ()
    ppu.Mask <- PpuState.MaskBgEnable
    let mutable met = 0
    let mutable near = 0

    for before in a12Ctrls do
        for after in a12Ctrls do
            for line in [| 0; 100; 239; 245; 261 |] do
                for dot in [| 0; 3; 4; 100; 259; 260; 300; 323; 324; 340 |] do
                    let states, clocks = clocksAfterSwitch before after line dot
                    let mutable next = 0

                    for struct (scanline, cycle, i) in states do
                        ppu.Scanline <- scanline
                        ppu.Cycle <- cycle

                        while next < clocks.Length && clocks.[next] <= i do
                            next <- next + 1

                        let cap = PpuTiming.dotsUntilVBlankOrFrame ppu

                        for n in [| 1; 2; 3; 4; 40; 190 |] do
                            let predicted = min cap (PpuTiming.dotsUntilIrqClock ppu n cap)

                            if predicted < 1 then
                                failwith $"line {ppu.Scanline} dot {ppu.Cycle} n={n}: 予測 {predicted}"

                            if next + n - 1 < clocks.Length then
                                let actual = clocks.[next + n - 1] - i

                                if predicted > actual then
                                    failwith
                                        $"ctrl {before}→{after}（{line}, {dot}）line {ppu.Scanline} dot {ppu.Cycle} n={n}: 予測 {predicted} / 実際 {actual}"

                                if actual < cap && n > 1 then
                                    met <- met + 1

                                    if actual - predicted <= 2 * PpuTiming.CyclesPerLine + n then
                                        near <- near + 1

    Assert.True(met > 100000, $"cap より前に当たった組が少ない: {met}")
    Assert.True((near = met), $"2 行より早く見積もった組がある: {met - near} / {met}")

[<Fact>]
let ``描画なしのときは、MMC3 のカウンタが進む予定は無い`` () =
    Assert.Equal(System.Int32.MaxValue, PpuTiming.dotsUntilIrqClock (PpuState.create ()) 1 1000)

let private tickLineByLine (ppu: PpuState) (irq: Mmc3Irq) (lines: int) =
    let high flag =
        if ppu.Ctrl &&& flag <> 0uy then 0x1000us else 0us

    for _ in 1..lines do
        for dot in 1 .. PpuTiming.CyclesPerLine do
            match dot with
            | 4
            | 324 -> irq.NotifyAddress(high PpuState.CtrlBgPattern)
            | 260 -> irq.NotifyAddress(high PpuState.CtrlSpritePattern)
            | _ -> ()

            irq.TickPpu()

[<Fact>]
let ``まとめて飛ばした行の A12 は、1 ドットずつ知らせたときと同じだけカウンタを進める`` () =
    let mutable fired = 0

    for ctrl in a12Ctrls do
        for lastA12 in [| false; true |] do
            for lowCycles in [| 0; 1; 2; 500 |] do
                for counter in [| 0uy; 1uy; 7uy |] do
                    for latch in [| 0uy; 3uy |] do
                        for reload in [| false; true |] do
                            for reaching in [| false; true |] do
                                for delay in [| 0; 4 |] do
                                    for lines in [| 1; 2; 3; 8; 40 |] do
                                        let ppu = PpuState.create ()
                                        ppu.Mask <- PpuState.MaskSprEnable
                                        ppu.Ctrl <- ctrl

                                        let one, many = Mmc3Irq(), Mmc3Irq()

                                        for irq in [| one; many |] do
                                            irq.OnlyOnReachingZero <- reaching
                                            irq.TriggerDelay <- delay

                                            irq.Restore
                                                { irq.FullSnapshot() with
                                                    Latch = latch
                                                    Counter = counter
                                                    Enabled = true
                                                    ReloadPending = reload
                                                    LastA12 = lastA12
                                                    LowCycles = lowCycles }

                                        tickLineByLine ppu one lines
                                        CpuPpuSync.tickA12Lines ppu many lines
                                        Assert.Equal(one.FullSnapshot(), many.FullSnapshot())

                                        if many.Pending then
                                            fired <- fired + 1

    Assert.True(fired > 100, $"割り込みが立った組が少ない: {fired}")

let private sameDots (mask: byte) =
    let one = PpuState.create ()
    let many = PpuState.create ()
    let oneBus = PpuBus([||], Horizontal)
    let manyBus = PpuBus([||], Horizontal)

    for p in [| one; many |] do
        p.Mask <- mask
        p.T <- 0x2C6Bus
        p.V <- 0x0000us

    let writeDot = 290
    let mutable steps = 0

    while many.FrameCount < 3UL do
        let untilWrite =
            if many.Scanline = PpuTiming.PreRenderLine && many.Cycle < writeDot then
                writeDot - many.Cycle
            else
                System.Int32.MaxValue

        let n = min (PpuTiming.dotsUntilEvent many) untilWrite
        Ppu.stepMany many manyBus n |> ignore

        for _ in 1..n do
            Ppu.step one oneBus |> ignore

        steps <- steps + 1

        if many.Scanline = PpuTiming.PreRenderLine && many.Cycle = writeDot then
            for p in [| one; many |] do
                p.T <- p.T ^^^ 0x7BE0us

        let a = (one.Scanline, one.Cycle, one.FrameCount, one.V, one.Status)
        let b = (many.Scanline, many.Cycle, many.FrameCount, many.V, many.Status)

        if a <> b then
            failwith $"{steps} 回目: 1 ドットずつ {a} / まとめて {b}"

    Assert.True(steps > 3 * 262)

[<Fact>]
let ``描き始めの前の行をまとめて進めても、1 ドットずつ進めたときと同じ所に止まる`` () =
    sameDots (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable)
    sameDots PpuState.MaskBgEnable
    sameDots 0uy
