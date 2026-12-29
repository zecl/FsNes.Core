module FsNes.Core.Tests.Unit.Apu.ApuAdvanceTests

open Xunit
open FsNes.Core.Apu

let private snapshot (s: ApuState) : string =
    let join (a: int16[]) =
        a |> Array.map string |> String.concat ","

    sprintf
        "%A|%A|%A|%A|%A|%A|even=%b irq=%b clear=%b acc=%d w=%d c=%d|sum=%d:%d,%d,%d,%d,%d/%d|%s|%s"
        s.FrameCounter
        s.Pulse1
        s.Pulse2
        s.Triangle
        (let copy = { s.Noise with Shift = s.Noise.Shift }
         NoiseChannel.settle copy
         copy)
        s.Dmc
        s.EvenCycle
        s.FrameIrq
        s.FrameIrqClear
        s.SampleAcc
        s.PcmWrite
        s.PcmCount
        s.SumMix
        s.SumPulse1
        s.SumPulse2
        s.SumTriangle
        s.SumNoise
        s.SumDmc
        s.SumCycles
        (join s.PcmBuffer)
        (join s.StemBuffer)

let private writable =
    [| 0x4000us .. 0x4013us |] |> Array.append [| 0x4015us; 0x4017us |]

let private pickCycles (rng: System.Random) : int =
    match rng.Next 4 with
    | 0 -> rng.Next 4
    | 1 -> rng.Next 64
    | 2 -> rng.Next 1200
    | _ -> rng.Next 40000

let private run (seed: int) (rounds: int) : unit =
    let rng = System.Random seed

    let start () =
        let s = Apu.initial () |> Apu.setStems (seed % 2 = 0)

        if seed % 4 = 3 then
            s.AudibleMask <-
                { AudibleMask.allOn with
                    Pulse2 = false
                    Noise = false }

        s

    let slow = start ()
    let fast = start ()

    for round in 1..rounds do
        let n = pickCycles rng
        let quiet = Apu.quietCycles slow
        let needs0 = Apu.dmcNeedsByte slow
        let aborts0 = Apu.dmcAborts slow
        let irq0 = Apu.irqAsserted slow

        for i in 1..n do
            Apu.tickCpuCycle slow 0 |> ignore

            if i < quiet then
                Assert.True(
                    Apu.dmcNeedsByte slow = needs0
                    && Apu.dmcAborts slow = aborts0
                    && Apu.irqAsserted slow = irq0,
                    $"seed={seed} round={round}: quietCycles={quiet} だが {i} サイクル目に DMC か IRQ が変わった"
                )

        Apu.advance fast n |> ignore
        Assert.True(snapshot slow = snapshot fast, $"seed={seed} round={round} n={n} で食い違った")

        if Apu.dmcNeedsByte slow then
            let b = byte (rng.Next 256)
            Apu.dmcProvideByte slow b |> ignore
            Apu.dmcProvideByte fast b |> ignore

        if rng.Next 3 > 0 then
            let addr = writable.[rng.Next writable.Length]

            let value =
                match addr with
                | 0x4013us -> byte (rng.Next 4)
                | 0x4010us -> byte (rng.Next 256) &&& 0xCFuy ||| byte (rng.Next 16)
                | _ -> byte (rng.Next 256)

            Apu.writeRegister slow addr value |> ignore
            Apu.writeRegister fast addr value |> ignore

            if rng.Next 8 = 0 then
                Apu.readStatus slow |> ignore
                Apu.readStatus fast |> ignore

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
[<InlineData(5)>]
[<InlineData(6)>]
[<InlineData(7)>]
[<InlineData(8)>]
let ``advance は tickCpuCycle を n 回呼んだのと同じ状態になる`` (seed: int) = run seed 400

let private dmcState (rate: int) (bits: int) (wait: int) : ApuState =
    let s = Apu.initial ()
    Apu.writeRegister s 0x4017us 0x40uy |> ignore
    s.FrameCounter.ResetDelay <- 0
    Apu.writeRegister s 0x4010us (byte rate) |> ignore
    let dmc = s.Dmc
    dmc.Enabled <- true
    dmc.BitsRemaining <- bits
    dmc.RateValue <- wait
    dmc.ShiftReg <- 0x35
    dmc.SampleBuffer <- 0x5A
    s

[<Fact>]
let ``DMC が次のバイトを欲しがるまでの長さを、どのレートのどのビットからでもぴったり見積もる`` () =
    for rate in 0..15 do
        let period = DmcChannel.rateTable.[rate]

        for bits in 1..8 do
            for wait in [ period; period - 1; 1 ] do
                for silence in [ false; true ] do
                    let s = dmcState rate bits wait
                    s.Dmc.BytesRemaining <- 10
                    s.Dmc.Silence <- silence
                    let quiet = Apu.quietCycles s
                    let mutable ticks = 0

                    while not (Apu.dmcNeedsByte s) && ticks < 5000 do
                        Apu.tickCpuCycle s 0 |> ignore
                        ticks <- ticks + 1

                    Assert.True(
                        (ticks = quiet),
                        $"rate={rate} bits={bits} wait={wait} silence={silence}: 見積もり {quiet}、実際 {ticks}"
                    )

[<Fact>]
let ``最後のバイトを読んだ直後に、読み足しと取り消しが起きる時刻を遅く見積もらない`` () =
    let mutable changed = 0

    for bits in 1..8 do
        for wait in 1..12 do
            for delay in 0..6 do
                for plan in 0..63 do
                    let s = dmcState 15 bits wait
                    s.Dmc.DmaDelay <- delay
                    s.Dmc.StopPlan <- plan
                    let quiet = Apu.quietCycles s
                    let mutable ticks = 0

                    while not (Apu.dmcNeedsByte s || Apu.dmcAborts s) && ticks < 500 do
                        Apu.tickCpuCycle s 0 |> ignore
                        ticks <- ticks + 1

                    if ticks < 500 then
                        changed <- changed + 1

                        Assert.True(
                            (quiet <= ticks),
                            $"bits={bits} wait={wait} delay={delay} plan={plan}: 見積もり {quiet}、実際 {ticks}"
                        )

    Assert.True(changed > 100, $"読み足しか取り消しが起きた組が {changed} しか無い")

[<Fact>]
let ``advance 0 は何も変えない`` () =
    let s = Apu.initial ()
    Apu.writeRegister s 0x4015us 0x1Fuy |> ignore
    let before = snapshot s
    Apu.advance s 0 |> ignore
    Assert.Equal(before, snapshot s)

[<Fact>]
let ``途中の合計は 1 サンプルごとに 0 へ戻る`` () =
    let s = Apu.initial () |> Apu.setStems true

    for addr, value in
        [ 0x4015us, 0x0Fuy
          0x4000us, 0xBFuy
          0x4002us, 0xFFuy
          0x4003us, 0x00uy
          0x4004us, 0xBFuy
          0x4006us, 0xFFuy
          0x4007us, 0x00uy
          0x4008us, 0xFFuy
          0x400Aus, 0xFFuy
          0x400Bus, 0x00uy
          0x400Cus, 0x3Fuy
          0x400Eus, 0x04uy
          0x400Fus, 0x00uy
          0x4011us, 0x40uy ] do
        Apu.writeRegister s addr value |> ignore

    let mutable seen = 0, 0, 0, 0

    for _ in 1..30000 do
        Apu.tickCpuCycle s 0 |> ignore
        Assert.InRange(s.SumCycles, 0, 41)

        for sum, most in
            [ s.SumMix, Mixer.pulseLevel 30 + Mixer.tndLevel 15 15 0x40
              s.SumPulse1, Mixer.pulseLevel 15
              s.SumPulse2, Mixer.pulseLevel 15
              s.SumTriangle, Mixer.tndLevel 15 0 0
              s.SumNoise, Mixer.tndLevel 0 15 0 ] do
            Assert.InRange(sum, 0, most * s.SumCycles)

        Assert.Equal(Mixer.tndLevel 0 0 0x40 * s.SumCycles, s.SumDmc)

        let a, b, c, d = seen
        seen <- max a s.SumPulse1, max b s.SumPulse2, max c s.SumTriangle, max d s.SumNoise

    let a, b, c, d = seen
    Assert.True(a > 0 && b > 0 && c > 0 && d > 0, $"鳴っていないチャンネルがある {seen}")

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``1 サンプルの途中で $4011 を書くと、DMC は式を通した値をサイクル数で平均した大きさになる`` (many: bool) =
    let s = Apu.initial () |> Apu.setStems true

    let run n =
        if many then
            Apu.advance s n |> ignore
        else
            Apu.tickCycles s n |> ignore

    while s.PcmCount = 0 do
        run 1

    run 10
    Apu.writeRegister s 0x4011us 0x40uy |> ignore

    while s.PcmCount < 2 do
        run 1

    run 60

    let cycles =
        [ 40; 41 ]
        |> List.map (fun n -> int16 (Mixer.tndOut 0 0 0x40 * float (n - 10) / float n * 32767.0))

    Assert.Equal(0s, s.PcmBuffer.[0])
    Assert.Contains(s.PcmBuffer.[1], cycles)
    Assert.Equal(s.PcmBuffer.[1], s.StemBuffer.[Apu.StemCount + 4])
    Assert.Equal(int16 (Mixer.tndOut 0 0 0x40 * 32767.0), s.PcmBuffer.[2])

/// 矩形波 2 本・三角波・ノイズを、1 サンプルの途中で何度も切り替わる速さで鳴らす
let private busy () : ApuState =
    let s = Apu.initial ()

    for addr, value in
        [ 0x4015us, 0x0Fuy
          0x4000us, 0xBFuy
          0x4002us, 0x09uy
          0x4003us, 0x08uy
          0x4004us, 0x7Cuy
          0x4006us, 0x0Cuy
          0x4007us, 0x08uy
          0x4008us, 0xFFuy
          0x400Aus, 0x05uy
          0x400Bus, 0x08uy
          0x400Cus, 0x3Duy
          0x400Eus, 0x02uy
          0x400Fus, 0x08uy
          0x4011us, 0x30uy ] do
        Apu.writeRegister s addr value |> ignore

    Apu.tickCycles s 30000 |> ignore
    s

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``1 サンプルは、サイクルごとに式を通した値の平均になる`` (many: bool) =
    let probe = busy ()
    let s = busy ()
    let first = s.PcmWrite
    let expected = ResizeArray<float>()
    let mutable sum = 0.0
    let mutable cycles = s.SumCycles
    let mutable moved = false
    let mutable last = nan

    while expected.Count < 300 do
        let before = probe.PcmWrite
        Apu.tickCpuCycle probe 0 |> ignore

        let v =
            Mixer.mix
                (PulseChannel.output probe.Pulse1)
                (PulseChannel.output probe.Pulse2)
                (TriangleChannel.output probe.Triangle)
                (NoiseChannel.output probe.Noise)
                (DmcChannel.output probe.Dmc)

        moved <- moved || (last <> v && cycles > 0)
        last <- v
        sum <- sum + v
        cycles <- cycles + 1

        if probe.PcmWrite <> before then
            expected.Add(sum / float cycles * 32767.0)
            sum <- 0.0
            cycles <- 0

    Assert.True(moved, "1 サンプルの途中で音量が変わっていない")

    if many then
        Apu.advance s 12500 |> ignore
    else
        Apu.tickCycles s 12500 |> ignore

    for i in 1..299 do
        let got = float s.PcmBuffer.[(first + i) % AudioBuffer.Capacity]
        Assert.InRange(got, expected.[i] - 1.01, expected.[i] + 0.01)

let private sameAsTicks (prepare: ApuState -> unit) (expansionLevel: int) (cycles: int) : unit =
    let slow = busy ()
    let fast = busy ()
    prepare slow
    prepare fast
    slow.PcmCount <- 0
    fast.PcmCount <- 0

    for _ in 1..cycles do
        Apu.tickCpuCycle slow expansionLevel |> ignore

    Apu.advanceWith fast cycles expansionLevel |> ignore
    let samples (s: ApuState) = Apu.drainPcm s |> snd
    let expected = samples slow
    Assert.Contains(expected, fun v -> v <> 0s)
    Assert.Equal<int16[]>(expected, samples fast)
    Assert.Equal(slow.PcmWrite, fast.PcmWrite)
    Assert.Equal(slow.SampleAcc, fast.SampleAcc)
    Assert.Equal(slow.SumCycles, fast.SumCycles)

[<Fact>]
let ``読み戻した直後の短い 1 サンプルも、1 サイクルずつ進めたのと同じ値になる`` () =
    for rest in 1..40 do
        for cycles in [ rest; 2000 ] do
            sameAsTicks
                (fun s ->
                    s.SampleAcc <- Apu.ApuClockHz - 44_100 * rest
                    s.SumMix <- 0
                    s.SumCycles <- 0)
                0
                cycles

[<Theory>]
[<InlineData(20000)>]
[<InlineData(-20000)>]
[<InlineData(200000)>]
let ``拡張音源を足しても、1 サイクルずつ進めたのと同じ値になる`` (level: int) = sameAsTicks ignore level 20000

[<Fact>]
let ``控えた拡張音源の値は、最初の大きさを超えて溜まっても順に使われる`` () =
    let slow = busy ()
    let fast = busy ()
    slow.PcmCount <- 0
    fast.PcmCount <- 0
    let first = fast.ExpansionLevels.Length
    let cycles = 100_000
    let level (cycle: int) = cycle % 7919 - 4000
    Apu.followExpansion fast

    for cycle in 1..cycles do
        Apu.tickCpuCycle slow (level cycle) |> ignore
        let due = Apu.cyclesToExpansion fast <= 1
        Apu.passExpansion fast 1

        if due then
            Apu.keepExpansion fast (level cycle)

    Assert.True(fast.ExpansionCount > first * 2, $"控えが {fast.ExpansionCount} 個しか溜まらなかった")
    Apu.advance fast cycles |> ignore
    Assert.Equal<int16[]>(Apu.drainPcm slow |> snd, Apu.drainPcm fast |> snd)
    Assert.Equal(0, fast.ExpansionCount)

[<Fact>]
let ``拡張音源を控える時刻は、まとめて並べても 1 サイクルずつ数えたのと同じ`` () =
    let rnd = System.Random(77)
    let slow = busy ()
    let fast = busy ()
    Apu.followExpansion slow
    Apu.followExpansion fast
    let first = fast.ExpansionLevels.Length

    for trial in 1..400 do
        let cycles =
            if trial = 200 then
                60_000
            else
                1 + rnd.Next(if trial % 2 = 0 then 100 else 3_000)

        let from = slow.ExpansionCount

        for cycle in 1..cycles do
            let due = Apu.cyclesToExpansion slow <= 1
            Apu.passExpansion slow 1

            if due then
                Apu.keepExpansion slow cycle

        Assert.Equal(from, Apu.markExpansion fast cycles)
        Assert.Equal(slow.ExpansionAcc, fast.ExpansionAcc)
        Assert.Equal(slow.ExpansionCount, fast.ExpansionCount)

    let count = slow.ExpansionCount
    Assert.True(count > first * 2, $"控えが {count} 個しか溜まらなかった")
    Assert.Equal<int[]>(slow.ExpansionLevels.[.. count - 1], fast.ExpansionLevels.[.. count - 1])
