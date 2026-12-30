namespace FsNes.Core.Apu

module Apu =

    [<Literal>]
    let private BinCount = 64

    let initial () : ApuState =
        { FrameCounter = FrameCounter.initial ()
          Pulse1 = PulseChannel.initial true
          Pulse2 = PulseChannel.initial false
          Triangle = TriangleChannel.initial ()
          Noise = NoiseChannel.initial ()
          Dmc = DmcChannel.initial ()
          EvenCycle = false
          FrameIrq = false
          FrameIrqClear = false
          SampleAcc = 0
          SumMix = 0
          SumPulse1 = 0
          SumPulse2 = 0
          SumTriangle = 0
          SumNoise = 0
          SumDmc = 0
          SumCycles = 0
          PcmBuffer = Array.zeroCreate<int16> AudioBuffer.Capacity
          PcmWrite = 0
          PcmCount = 0
          AudibleMask = AudibleMask.allOn
          StemBuffer = [||]
          StemsOn = false
          SampleBins = Array.zeroCreate (BinCount + 1)
          SampleSteps = Array.zeroCreate (BinCount + 1)
          SampleEnds = Array.zeroCreate (BinCount + 1)
          ExpansionLevels = Array.zeroCreate 1024
          ExpansionCount = 0
          ExpansionRead = 0
          ExpansionAcc = 0 }

    let private clockQuarter (state: ApuState) : ApuState =
        PulseChannel.clockEnvelope state.Pulse1 |> ignore
        PulseChannel.clockEnvelope state.Pulse2 |> ignore
        TriangleChannel.clockLinear state.Triangle |> ignore
        NoiseChannel.clockEnvelope state.Noise |> ignore
        state

    let private clockHalf (state: ApuState) : ApuState =
        state.Pulse1 |> PulseChannel.clockLength |> PulseChannel.clockSweep |> ignore
        state.Pulse2 |> PulseChannel.clockLength |> PulseChannel.clockSweep |> ignore
        TriangleChannel.clockLength state.Triangle |> ignore
        NoiseChannel.clockLength state.Noise |> ignore
        state

    let writeRegister (state: ApuState) (addr: uint16) (value: byte) : ApuState =
        match addr with
        | a when a >= 0x4000us && a <= 0x4003us ->
            let next = FrameCounter.halfNext state.FrameCounter
            PulseChannel.writeAt next state.Pulse1 (int (a - 0x4000us)) value |> ignore
            state
        | a when a >= 0x4004us && a <= 0x4007us ->
            let next = FrameCounter.halfNext state.FrameCounter
            PulseChannel.writeAt next state.Pulse2 (int (a - 0x4004us)) value |> ignore
            state
        | a when a >= 0x4008us && a <= 0x400Bus ->
            let next = FrameCounter.halfNext state.FrameCounter
            TriangleChannel.writeAt next state.Triangle (int (a - 0x4008us)) value |> ignore
            state
        | a when a >= 0x400Cus && a <= 0x400Fus ->
            let next = FrameCounter.halfNext state.FrameCounter
            NoiseChannel.writeAt next state.Noise (int (a - 0x400Cus)) value |> ignore
            state
        | a when a >= 0x4010us && a <= 0x4013us ->
            DmcChannel.write state.Dmc (int (a - 0x4010us)) value |> ignore
            state
        | 0x4015us ->
            PulseChannel.setEnabled state.Pulse1 (value &&& 0x01uy <> 0uy) |> ignore
            PulseChannel.setEnabled state.Pulse2 (value &&& 0x02uy <> 0uy) |> ignore
            TriangleChannel.setEnabled state.Triangle (value &&& 0x04uy <> 0uy) |> ignore
            NoiseChannel.setEnabled state.Noise (value &&& 0x08uy <> 0uy) |> ignore

            DmcChannel.setEnabled state.Dmc (value &&& 0x10uy <> 0uy) state.EvenCycle
            |> ignore

            state.Dmc.Irq <- false
            state
        | 0x4017us ->
            let fc = FrameCounter.write state.FrameCounter value state.EvenCycle

            if fc.IrqInhibit then
                state.FrameIrq <- false

            if fc.Mode5Step then
                state |> clockQuarter |> clockHalf
            else
                state
        | _ -> state

    let readStatus (state: ApuState) : ApuState * byte =
        let mutable status = 0uy

        if state.Pulse1.LengthCounter > 0 then
            status <- status ||| 0x01uy

        if state.Pulse2.LengthCounter > 0 then
            status <- status ||| 0x02uy

        if state.Triangle.LengthCounter > 0 then
            status <- status ||| 0x04uy

        if state.Noise.LengthCounter > 0 then
            status <- status ||| 0x08uy

        if state.Dmc.BytesRemaining > 0 then
            status <- status ||| 0x10uy

        if state.FrameIrq then
            status <- status ||| 0x40uy

        if state.Dmc.Irq then
            status <- status ||| 0x80uy

        state.FrameIrqClear <- state.FrameIrq
        state, status

    let irqAsserted (state: ApuState) : bool =
        (state.FrameIrq && not state.FrameCounter.IrqInhibit) || state.Dmc.Irq


    [<Literal>]
    let ApuClockHz = 1_789_773

    [<Literal>]
    let private OutHz = 44_100

    let private currentSample (state: ApuState) (expansionLevel: int) : int16 =
        let m = Mixer.average state.SumMix (max 1 state.SumCycles)

        let mixed = m + float expansionLevel * FsNes.Core.Mapper.ExpansionVolume.Unit

        let clamped =
            if mixed > 1.0 then 1.0
            elif mixed < -1.0 then -1.0
            else mixed

        int16 (clamped * 32767.0)

    [<Literal>]
    let StemCount = 5

    let private writeStems (state: ApuState) (write: int) : unit =
        let mask = state.AudibleMask
        let at = write * StemCount
        let n = max 1 state.SumCycles

        let put i (audible: bool) (v: float) =
            state.StemBuffer.[at + i] <- if audible then int16 (min 1.0 v * 32767.0) else 0s

        put 0 mask.Pulse1 (Mixer.average state.SumPulse1 n)
        put 1 mask.Pulse2 (Mixer.average state.SumPulse2 n)
        put 2 mask.Triangle (Mixer.average state.SumTriangle n)
        put 3 mask.Noise (Mixer.average state.SumNoise n)
        put 4 mask.Dmc (Mixer.average state.SumDmc n)

    let setStems (on: bool) (state: ApuState) : ApuState =
        if on && state.StemBuffer.Length = 0 then
            state.StemBuffer <- Array.zeroCreate (AudioBuffer.Capacity * StemCount)

        if on && not state.StemsOn then
            state.SumPulse1 <- 0
            state.SumPulse2 <- 0
            state.SumTriangle <- 0
            state.SumNoise <- 0
            state.SumDmc <- 0

        state.StemsOn <- on
        state

    let private takeExpansion (state: ApuState) (expansionLevel: int) : int =
        if state.ExpansionRead < state.ExpansionCount then
            let kept = state.ExpansionLevels.[state.ExpansionRead]
            state.ExpansionRead <- state.ExpansionRead + 1

            if state.ExpansionRead = state.ExpansionCount then
                state.ExpansionRead <- 0
                state.ExpansionCount <- 0

            kept
        else
            expansionLevel

    let private writeSample (state: ApuState) (level: int) : unit =
        let expansionLevel = takeExpansion state level
        let write = state.PcmWrite

        if state.StemsOn then
            writeStems state write
            state.SumPulse1 <- 0
            state.SumPulse2 <- 0
            state.SumTriangle <- 0
            state.SumNoise <- 0
            state.SumDmc <- 0

        FsNes.Core.FastArray.setUnchecked write (currentSample state expansionLevel) state.PcmBuffer
        state.PcmWrite <- (write + 1) % AudioBuffer.Capacity

        state.PcmCount <-
            if state.PcmCount >= AudioBuffer.Capacity then
                AudioBuffer.Capacity
            else
                state.PcmCount + 1

        state.SumMix <- 0
        state.SumCycles <- 0

    let private flushSamples (state: ApuState) (acc0: int) (expansionLevel: int) : ApuState =
        let mutable acc = acc0

        while acc >= ApuClockHz do
            writeSample state expansionLevel
            acc <- acc - ApuClockHz

        state.SampleAcc <- acc
        state

    let private sampleTick (state: ApuState) (expansionLevel: int) : ApuState =
        flushSamples state (state.SampleAcc + OutHz) expansionLevel

    let drainPcm (state: ApuState) : ApuState * int16[] =
        let samples = AudioBuffer.drain state.PcmBuffer state.PcmWrite state.PcmCount
        state.PcmCount <- 0
        state, samples

    let drainPcmWithStems (state: ApuState) : ApuState * int16[] * int16[] =
        let count = state.PcmCount

        let stems =
            if state.StemsOn then
                let start = (state.PcmWrite - count + AudioBuffer.Capacity) % AudioBuffer.Capacity
                let result = Array.zeroCreate<int16> (count * StemCount)

                for i in 0 .. count - 1 do
                    let from = ((start + i) % AudioBuffer.Capacity) * StemCount
                    Array.blit state.StemBuffer from result (i * StemCount) StemCount

                result
            else
                [||]

        let state', samples = drainPcm state
        state', samples, stems

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private stemPulse (state: ApuState) (p1: int) (p2: int) (cycles: int) : unit =
        if state.StemsOn then
            state.SumPulse1 <- state.SumPulse1 + Mixer.pulseLevel p1 * cycles
            state.SumPulse2 <- state.SumPulse2 + Mixer.pulseLevel p2 * cycles

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private stemTnd (state: ApuState) (t: int) (n: int) (d: int) (cycles: int) : unit =
        if state.StemsOn then
            state.SumTriangle <- state.SumTriangle + Mixer.tndLevel t 0 0 * cycles
            state.SumNoise <- state.SumNoise + Mixer.tndLevel 0 n 0 * cycles
            state.SumDmc <- state.SumDmc + Mixer.tndLevel 0 0 d * cycles

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private addPulse (state: ApuState) (p1: int) (p2: int) (cycles: int) : unit =
        state.SumMix <- state.SumMix + Mixer.pulseLevel (p1 + p2) * cycles
        stemPulse state p1 p2 cycles

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private addTnd (state: ApuState) (t: int) (n: int) (d: int) (cycles: int) : unit =
        state.SumMix <- state.SumMix + Mixer.tndLevel t n d * cycles
        stemTnd state t n d cycles

    let private addStep (bins: int[]) (steps: int[]) (ends: int[]) (bin: int) (pos: int) (delta: int) : int =
        let mutable b = bin
        let mutable edge = FsNes.Core.FastArray.itemUnchecked b ends

        while edge < pos do
            b <- b + 1
            edge <- FsNes.Core.FastArray.itemUnchecked b ends

        FsNes.Core.FastArray.setUnchecked b (FsNes.Core.FastArray.itemUnchecked b bins + delta * (edge - pos)) bins
        FsNes.Core.FastArray.setUnchecked b (FsNes.Core.FastArray.itemUnchecked b steps + delta) steps
        b

    let tickCpuCycle (state: ApuState) (expansionLevel: int) : ApuState =
        if state.FrameIrqClear && not state.EvenCycle then
            state.FrameIrqClear <- false
            state.FrameIrq <- false

        let ev = FrameCounter.tick state.FrameCounter

        if ev.Irq then
            state.FrameIrq <- not state.FrameCounter.IrqInhibit || state.FrameCounter.Cycle <> 0

        if not state.EvenCycle then
            PulseChannel.clockTimer state.Pulse1 |> ignore
            PulseChannel.clockTimer state.Pulse2 |> ignore
            NoiseChannel.clockTimer state.Noise |> ignore

        TriangleChannel.clockTimer state.Triangle |> ignore
        DmcChannel.clockTimer state.Dmc |> ignore

        state.EvenCycle <- not state.EvenCycle

        if ev.Quarter then
            clockQuarter state |> ignore

        if ev.Half then
            clockHalf state |> ignore

        let mask = state.AudibleMask

        addPulse
            state
            (if mask.Pulse1 then PulseChannel.output state.Pulse1 else 0)
            (if mask.Pulse2 then PulseChannel.output state.Pulse2 else 0)
            1

        addTnd
            state
            (if mask.Triangle then
                 TriangleChannel.output state.Triangle
             else
                 0)
            (if mask.Noise then NoiseChannel.output state.Noise else 0)
            (if mask.Dmc then DmcChannel.output state.Dmc else 0)
            1

        state.SumCycles <- state.SumCycles + 1
        sampleTick state expansionLevel

    let tickCycles (state: ApuState) (cpuCycles: int) : ApuState =
        let mutable s = state

        for _ in 1..cpuCycles do
            s <- tickCpuCycle s 0

        s


    let private frameQuiet (fc: FrameCounter.State) : int =
        if fc.ResetDelay > 0 then
            0
        else
            let c = fc.Cycle

            let next =
                if fc.Mode5Step then
                    if c < 7457 then 7457
                    elif c < 14913 then 14913
                    elif c < 22371 then 22371
                    elif c < 37281 then 37281
                    elif c < 37282 then 37282
                    else System.Int32.MaxValue
                else if c < 7457 then
                    7457
                elif c < 14913 then
                    14913
                elif c < 22371 then
                    22371
                elif c < 29828 then
                    29828
                elif c < 29830 then
                    c + 1
                else
                    System.Int32.MaxValue

            if next = System.Int32.MaxValue then next else next - c - 1

    let private sampleQuiet (state: ApuState) : int =
        (ApuClockHz - state.SampleAcc + OutHz - 1) / OutHz - 1

    [<Literal>]
    let private Never = System.Int32.MaxValue

    let private advancePulses (state: ApuState) (clocks: int) (cycles: int) (lead: int) : int =
        let a = state.Pulse1
        let b = state.Pulse2
        let mask = state.AudibleMask
        let levelA = if mask.Pulse1 then PulseChannel.level a else 0
        let levelB = if mask.Pulse2 then PulseChannel.level b else 0

        let mutable atA =
            if levelA = 0 then
                PulseChannel.clockTimerMany a clocks
                Never
            else
                a.TimerValue + 1

        let mutable atB =
            if levelB = 0 then
                PulseChannel.clockTimerMany b clocks
                Never
            else
                b.TimerValue + 1

        if levelA ||| levelB = 0 then
            0
        else
            let bins = state.SampleBins
            let steps = state.SampleSteps
            let ends = state.SampleEnds
            let mutable bin = 0
            let mutable outA = levelA * PulseChannel.duty a
            let mutable outB = levelB * PulseChannel.duty b
            let mutable pos = 0
            let mutable next = min atA atB
            let start = Mixer.pulseLevel (outA + outB)
            let mutable level = start

            while next <= clocks do
                let before = 2 * next - lead - 1
                stemPulse state outA outB (before - pos)
                pos <- before

                if atA = next then
                    a.DutyStep <- (a.DutyStep + 1) &&& 7
                    outA <- levelA * PulseChannel.duty a
                    atA <- atA + a.TimerPeriod + 1

                if atB = next then
                    b.DutyStep <- (b.DutyStep + 1) &&& 7
                    outB <- levelB * PulseChannel.duty b
                    atB <- atB + b.TimerPeriod + 1

                let after = Mixer.pulseLevel (outA + outB)

                if after <> level then
                    bin <- addStep bins steps ends bin before (after - level)
                    level <- after

                next <- min atA atB

            stemPulse state outA outB (cycles - pos)

            if levelA <> 0 then
                a.TimerValue <- atA - clocks - 1

            if levelB <> 0 then
                b.TimerValue <- atB - clocks - 1

            start

    let private advanceTriangle (state: ApuState) (cycles: int) : int =
        let triangle = state.Triangle
        let dmc = state.Dmc
        let mask = state.AudibleMask
        let bins = state.SampleBins
        let steps = state.SampleSteps
        let ends = state.SampleEnds
        let triangleOn = if mask.Triangle then 15 else 0
        let dmcOn = if mask.Dmc then 127 else 0
        let triangleSounds = TriangleChannel.sounds triangle

        let mutable triangleAt =
            if triangleSounds then
                triangle.TimerValue + 1
            else
                TriangleChannel.clockTimerMany triangle cycles
                Never

        let mutable dmcAt = DmcChannel.nextChange dmc
        let mutable dmcPos = 0
        let mutable t = TriangleChannel.output triangle &&& triangleOn
        let mutable d = dmc.OutputLevel &&& dmcOn
        let mutable pos = 0
        let mutable bin = 0
        let start = Mixer.tndLevel t 0 d
        let mutable level = start
        let mutable next = min triangleAt dmcAt

        while next <= cycles do
            stemTnd state t 0 d (next - 1 - pos)
            pos <- next - 1

            if triangleAt = next then
                triangle.SequenceStep <- (triangle.SequenceStep + 1) &&& 31
                t <- TriangleChannel.output triangle &&& triangleOn
                triangleAt <- triangleAt + triangle.TimerPeriod + 1

            if dmcAt = next then
                DmcChannel.skip dmc (next - 1 - dmcPos)
                DmcChannel.clockTimer dmc |> ignore
                dmcPos <- next
                d <- dmc.OutputLevel &&& dmcOn
                dmcAt <- next + DmcChannel.nextChange dmc

            let after = Mixer.tndLevel t 0 d

            if after <> level then
                bin <- addStep bins steps ends bin pos (after - level)
                level <- after

            next <- min triangleAt dmcAt

        stemTnd state t 0 d (cycles - pos)
        DmcChannel.skip dmc (cycles - dmcPos)

        if triangleSounds then
            triangle.TimerValue <- triangleAt - cycles - 1

        start

    let private advanceTnd (state: ApuState) (clocks: int) (cycles: int) (lead: int) : unit =
        let triangle = state.Triangle
        let noise = state.Noise
        let dmc = state.Dmc
        let mask = state.AudibleMask
        let bins = state.SampleBins
        let ends = state.SampleEnds
        let noiseLevel = if mask.Noise then NoiseChannel.level noise else 0
        let triangleOn = if mask.Triangle then 15 else 0
        let dmcOn = if mask.Dmc then 127 else 0
        let triangleSounds = TriangleChannel.sounds triangle

        let mutable triangleAt =
            if triangleSounds then
                triangle.TimerValue + 1
            else
                TriangleChannel.clockTimerMany triangle cycles
                Never

        let mutable noiseAt =
            if noiseLevel = 0 then
                NoiseChannel.clockTimerMany noise clocks
                Never
            else
                2 * (noise.TimerValue + 1) - lead

        let noiseStep = 2 * NoiseChannel.apuPeriod noise
        let mutable dmcAt = DmcChannel.nextChange dmc
        let mutable dmcPos = 0
        let mutable t = TriangleChannel.output triangle &&& triangleOn
        let mutable d = dmc.OutputLevel &&& dmcOn
        let mutable pos = 0
        let mutable bin = 0
        let mutable sum = 0

        while pos < cycles do
            let next = min triangleAt dmcAt
            let edge = FsNes.Core.FastArray.itemUnchecked bin ends
            let stop = min edge (min cycles (next - 1))

            if noiseLevel = 0 then
                stemTnd state t 0 d (stop - pos)
                sum <- sum + Mixer.tndLevel t 0 d * (stop - pos)
            else
                let mutable r = NoiseChannel.shift noise
                let mutable high = (1 - (r &&& 1)) * (stop - pos)

                while noiseAt <= stop do
                    let r' = NoiseChannel.step noise r
                    high <- high + ((r &&& 1) - (r' &&& 1)) * (stop - noiseAt + 1)
                    r <- r'
                    noiseAt <- noiseAt + noiseStep

                noise.Shift <- r
                stemTnd state t noiseLevel d high
                stemTnd state t 0 d (stop - pos - high)

                sum <-
                    sum
                    + Mixer.tndLevel t noiseLevel d * high
                    + Mixer.tndLevel t 0 d * (stop - pos - high)

            pos <- stop

            if stop = edge && stop < cycles then
                FsNes.Core.FastArray.setUnchecked bin (FsNes.Core.FastArray.itemUnchecked bin bins + sum) bins
                sum <- 0
                bin <- bin + 1

            if next <= cycles && stop = next - 1 then
                if triangleAt = next then
                    triangle.SequenceStep <- (triangle.SequenceStep + 1) &&& 31
                    t <- TriangleChannel.output triangle &&& triangleOn
                    triangleAt <- triangleAt + triangle.TimerPeriod + 1

                if dmcAt = next then
                    DmcChannel.skip dmc (next - 1 - dmcPos)
                    DmcChannel.clockTimer dmc |> ignore
                    dmcPos <- next
                    d <- dmc.OutputLevel &&& dmcOn
                    dmcAt <- next + DmcChannel.nextChange dmc

        FsNes.Core.FastArray.setUnchecked bin (FsNes.Core.FastArray.itemUnchecked bin bins + sum) bins
        DmcChannel.skip dmc (cycles - dmcPos)

        if triangleSounds then
            triangle.TimerValue <- triangleAt - cycles - 1

        if noiseLevel <> 0 then
            noise.TimerValue <- (noiseAt + lead) / 2 - clocks - 1

    [<Literal>]
    let private ShortSample = 40

    [<Literal>]
    let private ShortStep = 25_773

    [<Literal>]
    let private LongStep = 18_327

    let private shortScale = Mixer.pcmScale ShortSample
    let private longScale = Mixer.pcmScale (ShortSample + 1)

    let private planBins (state: ApuState) (cycles: int) : int =
        let ends = state.SampleEnds

        if state.SampleAcc + OutHz * cycles < ApuClockHz then
            FsNes.Core.FastArray.setUnchecked 0 cycles ends
            0
        else
            let limit = if state.StemsOn then 1 else BinCount
            let mutable at = (ApuClockHz - state.SampleAcc + OutHz - 1) / OutHz
            let mutable acc = state.SampleAcc + OutHz * at - ApuClockHz
            let mutable count = 0
            let mutable span = cycles

            while count < limit && at <= span do
                FsNes.Core.FastArray.setUnchecked count at ends
                count <- count + 1

                if count = limit then
                    span <- at
                elif acc >= ShortStep then
                    at <- at + ShortSample
                    acc <- acc - ShortStep
                else
                    at <- at + ShortSample + 1
                    acc <- acc + LongStep

            FsNes.Core.FastArray.setUnchecked count span ends
            count

    let private writeSpan (state: ApuState) (count: int) (start: int) (expansionLevel: int) : unit =
        let bins = state.SampleBins
        let steps = state.SampleSteps
        let ends = state.SampleEnds
        let mutable from = 0
        let mutable level = start

        if state.StemsOn || expansionLevel <> 0 || state.ExpansionCount > 0 then
            for i in 0 .. count - 1 do
                state.SumMix <- bins.[i] + level * (ends.[i] - from)
                level <- level + steps.[i]
                state.SumCycles <- state.SumCycles + ends.[i] - from
                writeSample state expansionLevel
                from <- ends.[i]
                bins.[i] <- 0
                steps.[i] <- 0
        else
            let pcm = state.PcmBuffer
            let mutable write = state.PcmWrite
            let mutable held = state.SumCycles

            if count > 0 then
                let edge = FsNes.Core.FastArray.itemUnchecked 0 ends
                let cycles = held + edge
                let sum = FsNes.Core.FastArray.itemUnchecked 0 bins + level * edge
                level <- level + FsNes.Core.FastArray.itemUnchecked 0 steps

                let pcmLevel =
                    if cycles = ShortSample then float sum * shortScale
                    elif cycles = ShortSample + 1 then float sum * longScale
                    else Mixer.average sum (max 1 cycles) * 32767.0

                FsNes.Core.FastArray.setUnchecked write (int16 pcmLevel) pcm
                write <- (write + 1) &&& (AudioBuffer.Capacity - 1)
                held <- 0
                from <- edge

            for i in 1 .. count - 1 do
                let edge = FsNes.Core.FastArray.itemUnchecked i ends
                let cycles = edge - from
                let sum = FsNes.Core.FastArray.itemUnchecked i bins + level * cycles
                level <- level + FsNes.Core.FastArray.itemUnchecked i steps
                FsNes.Core.FastArray.setUnchecked i 0 bins
                FsNes.Core.FastArray.setUnchecked i 0 steps
                let scale = if cycles = ShortSample then shortScale else longScale
                FsNes.Core.FastArray.setUnchecked write (Mixer.pcmSample sum scale) pcm
                write <- (write + 1) &&& (AudioBuffer.Capacity - 1)
                from <- edge

            state.PcmWrite <- write
            state.PcmCount <- min AudioBuffer.Capacity (state.PcmCount + count)
            state.SumCycles <- held

        let rest = FsNes.Core.FastArray.itemUnchecked count ends - from
        state.SumMix <- FsNes.Core.FastArray.itemUnchecked count bins + level * rest
        state.SumCycles <- state.SumCycles + rest
        FsNes.Core.FastArray.setUnchecked count 0 bins
        FsNes.Core.FastArray.setUnchecked count 0 steps

    let private advanceSpan (state: ApuState) (cycles: int) (expansionLevel: int) : int =
        let count = planBins state cycles
        let bins = state.SampleBins
        let steps = state.SampleSteps
        let k = FsNes.Core.FastArray.itemUnchecked count state.SampleEnds
        FsNes.Core.FastArray.setUnchecked 0 state.SumMix bins
        FsNes.Core.FastArray.setUnchecked 0 0 steps

        let lead = if state.EvenCycle then 0 else 1
        let apuClocks = (k + lead) / 2

        let pulse1 = state.Pulse1
        let pulse2 = state.Pulse2

        let pulseStart =
            if PulseChannel.level pulse1 ||| PulseChannel.level pulse2 = 0 then
                PulseChannel.clockTimerMany pulse1 apuClocks
                PulseChannel.clockTimerMany pulse2 apuClocks
                0
            else
                advancePulses state apuClocks k lead

        let noise = state.Noise

        let tndStart =
            if NoiseChannel.level noise = 0 then
                NoiseChannel.clockTimerMany noise apuClocks
                advanceTriangle state k
            else
                advanceTnd state apuClocks k lead
                0

        if k &&& 1 = 1 then
            state.EvenCycle <- not state.EvenCycle

        state.FrameCounter.Cycle <- state.FrameCounter.Cycle + k
        state.SampleAcc <- state.SampleAcc + OutHz * k - ApuClockHz * count

        writeSpan state count (pulseStart + tndStart) expansionLevel
        k

    let advanceWith (state: ApuState) (cpuCycles: int) (expansionLevel: int) : ApuState =
        let mutable left = cpuCycles

        while state.FrameIrqClear && left > 0 do
            tickCpuCycle state expansionLevel |> ignore
            left <- left - 1

        while left > 0 do
            let quiet = min left (frameQuiet state.FrameCounter)

            if quiet > 0 then
                left <- left - advanceSpan state quiet expansionLevel
            else
                tickCpuCycle state expansionLevel |> ignore
                left <- left - 1

        state

    let advance (state: ApuState) (cpuCycles: int) : ApuState = advanceWith state cpuCycles 0

    let cyclesToSample (state: ApuState) : int = sampleQuiet state + 1

    let followExpansion (state: ApuState) : unit =
        state.ExpansionCount <- 0
        state.ExpansionRead <- 0
        state.ExpansionAcc <- state.SampleAcc

    let cyclesToExpansion (state: ApuState) : int =
        (ApuClockHz - state.ExpansionAcc + OutHz - 1) / OutHz

    let passExpansion (state: ApuState) (cycles: int) : unit =
        state.ExpansionAcc <- state.ExpansionAcc + OutHz * cycles

    let keepExpansion (state: ApuState) (level: int) : unit =
        if state.ExpansionCount = state.ExpansionLevels.Length then
            let grown = Array.zeroCreate (state.ExpansionCount * 2)
            Array.blit state.ExpansionLevels 0 grown 0 state.ExpansionCount
            state.ExpansionLevels <- grown

        state.ExpansionLevels.[state.ExpansionCount] <- level
        state.ExpansionCount <- state.ExpansionCount + 1
        state.ExpansionAcc <- state.ExpansionAcc - ApuClockHz

    let markExpansion (state: ApuState) (cycles: int) : int =
        let from = state.ExpansionCount
        let most = from + cycles / ShortSample + 1

        if most > state.ExpansionLevels.Length then
            let grown = Array.zeroCreate (max most (state.ExpansionLevels.Length * 2))
            Array.blit state.ExpansionLevels 0 grown 0 from
            state.ExpansionLevels <- grown

        let marks = state.ExpansionLevels
        let mutable at = cyclesToExpansion state
        let mutable count = from

        if at <= cycles then
            let mutable acc = state.ExpansionAcc + OutHz * at - ApuClockHz

            while at <= cycles do
                marks.[count] <- at
                count <- count + 1

                if acc >= ShortStep then
                    at <- at + ShortSample
                    acc <- acc - ShortStep
                else
                    at <- at + ShortSample + 1
                    acc <- acc + LongStep

        state.ExpansionCount <- count
        state.ExpansionAcc <- state.ExpansionAcc + OutHz * cycles - ApuClockHz * (count - from)
        from

    let quietCycles (state: ApuState) : int =
        let fc = state.FrameCounter
        let dmc = state.Dmc

        let frame =
            if state.FrameIrqClear || fc.ResetDelay > 0 then
                1
            elif fc.Mode5Step || fc.IrqInhibit then
                System.Int32.MaxValue
            elif fc.Cycle < 29828 then
                29828 - fc.Cycle
            else
                1

        let dmcAt =
            if DmcChannel.needsByte dmc || DmcChannel.aborts dmc then
                1
            elif dmc.BytesRemaining = 0 && dmc.StopPlan = 0 then
                System.Int32.MaxValue
            elif dmc.DmaDelay > 0 then
                min dmc.DmaDelay (max 1 dmc.RateValue)
            else
                DmcChannel.nextReload dmc

        min frame dmcAt

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let dmcNeedsByte (state: ApuState) : bool = DmcChannel.needsByte state.Dmc

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let dmcAborts (state: ApuState) : bool = DmcChannel.aborts state.Dmc

    let dmcAddress (state: ApuState) : uint16 = DmcChannel.currentAddress state.Dmc

    let dmcProvideByte (state: ApuState) (b: byte) : ApuState =
        DmcChannel.provideByte state.Dmc b |> ignore
        state

    let softReset (state: ApuState) : ApuState =
        let silenced = writeRegister state 0x4015us 0uy

        let last4017 =
            (if silenced.FrameCounter.Mode5Step then 0x80uy else 0uy)
            ||| (if silenced.FrameCounter.IrqInhibit then 0x40uy else 0uy)

        let rewritten = writeRegister silenced 0x4017us last4017

        rewritten.FrameCounter.ResetDelay <- 0
        rewritten.FrameCounter.Cycle <- 0
        rewritten.FrameIrq <- false
        rewritten.FrameIrqClear <- false
        rewritten.Triangle.SequenceStep <- 0
        rewritten.Dmc.OutputLevel <- rewritten.Dmc.OutputLevel &&& 1
        rewritten.Dmc.StopPlan <- 0
        rewritten.Dmc.LateDma <- 0
        rewritten
