namespace FsNes.Core.Mapper

type Vrc6AudioFull =
    { P1Enabled: bool
      P1Mode: bool
      P1Duty: int
      P1Volume: int
      P1Period: int
      P1Timer: int
      P1Step: int
      P2Enabled: bool
      P2Mode: bool
      P2Duty: int
      P2Volume: int
      P2Period: int
      P2Timer: int
      P2Step: int
      SawEnabled: bool
      SawRate: int
      SawPeriod: int
      SawTimer: int
      SawAccum: int
      SawStep: int
      SawHalf: bool
      Halt: bool
      FreqShift: int }

type Vrc6Audio() =

    let mutable p1Enabled = false
    let mutable p1Mode = false
    let mutable p1Duty = 0
    let mutable p1Volume = 0
    let mutable p1Period = 0
    let mutable p1Timer = 0
    let mutable p1Step = 0
    let mutable p2Enabled = false
    let mutable p2Mode = false
    let mutable p2Duty = 0
    let mutable p2Volume = 0
    let mutable p2Period = 0
    let mutable p2Timer = 0
    let mutable p2Step = 0
    let mutable sawEnabled = false
    let mutable sawRate = 0
    let mutable sawPeriod = 0
    let mutable sawTimer = 0
    let mutable sawAccum = 0
    let mutable sawStep = 0
    let mutable sawHalf = false
    let mutable halt = false
    let mutable freqShift = 0

    let effPeriod (p: int) = (p >>> freqShift) &&& 0xFFF

    let pulseOut (enabled: bool) (mode: bool) (duty: int) (volume: int) (step: int) : int =
        if not enabled then 0
        elif mode then volume
        elif step <= duty then volume
        else 0

    let reloadsAfter (timer: int) (period: int) (clocks: int) : struct (int * int) =
        let first = max timer 0 + 1

        if clocks < first then
            struct (0, timer - clocks)
        else
            let rest = clocks - first
            struct (1 + rest / (period + 1), period - rest % (period + 1))

    member _.Write(group: int, regIndex: int, value: byte) =
        match group, regIndex with
        | 0, 0 ->
            p1Mode <- value &&& 0x80uy <> 0uy
            p1Duty <- int (value >>> 4) &&& 0x7
            p1Volume <- int (value &&& 0x0Fuy)
        | 0, 1 -> p1Period <- (p1Period &&& 0xF00) ||| int value
        | 0, 2 ->
            p1Period <- (p1Period &&& 0x0FF) ||| ((int value &&& 0x0F) <<< 8)
            let en = value &&& 0x80uy <> 0uy

            if not en then
                p1Step <- 0

            p1Enabled <- en
        | 0, 3 ->
            halt <- value &&& 0x01uy <> 0uy

            freqShift <-
                if value &&& 0x04uy <> 0uy then 8
                elif value &&& 0x02uy <> 0uy then 4
                else 0
        | 1, 0 ->
            p2Mode <- value &&& 0x80uy <> 0uy
            p2Duty <- int (value >>> 4) &&& 0x7
            p2Volume <- int (value &&& 0x0Fuy)
        | 1, 1 -> p2Period <- (p2Period &&& 0xF00) ||| int value
        | 1, 2 ->
            p2Period <- (p2Period &&& 0x0FF) ||| ((int value &&& 0x0F) <<< 8)
            let en = value &&& 0x80uy <> 0uy

            if not en then
                p2Step <- 0

            p2Enabled <- en
        | 2, 0 -> sawRate <- int (value &&& 0x3Fuy)
        | 2, 1 -> sawPeriod <- (sawPeriod &&& 0xF00) ||| int value
        | 2, 2 ->
            sawPeriod <- (sawPeriod &&& 0x0FF) ||| ((int value &&& 0x0F) <<< 8)
            let en = value &&& 0x80uy <> 0uy

            if not en then
                sawAccum <- 0
                sawStep <- 0

            sawEnabled <- en
        | _ -> ()

    member _.TickCpuCycle() =
        if not halt then
            if p1Enabled then
                if p1Timer <= 0 then
                    p1Timer <- effPeriod p1Period
                    p1Step <- (p1Step + 1) &&& 0xF
                else
                    p1Timer <- p1Timer - 1

            if p2Enabled then
                if p2Timer <= 0 then
                    p2Timer <- effPeriod p2Period
                    p2Step <- (p2Step + 1) &&& 0xF
                else
                    p2Timer <- p2Timer - 1

            sawHalf <- not sawHalf

            if sawHalf then
                if sawTimer <= 0 then
                    sawTimer <- effPeriod sawPeriod

                    if sawEnabled then
                        if sawStep = 6 then
                            sawAccum <- 0
                            sawStep <- 0
                        else
                            sawAccum <- (sawAccum + sawRate) &&& 0xFF
                            sawStep <- sawStep + 1
                else
                    sawTimer <- sawTimer - 1

    member _.Advance(cycles: int) =
        if cycles > 0 && not halt then
            if p1Enabled then
                let struct (k, t) = reloadsAfter p1Timer (effPeriod p1Period) cycles
                p1Timer <- t
                p1Step <- (p1Step + k) &&& 0xF

            if p2Enabled then
                let struct (k, t) = reloadsAfter p2Timer (effPeriod p2Period) cycles
                p2Timer <- t
                p2Step <- (p2Step + k) &&& 0xF

            let clocks = if sawHalf then cycles / 2 else (cycles + 1) / 2

            if cycles &&& 1 = 1 then
                sawHalf <- not sawHalf

            let struct (k, t) = reloadsAfter sawTimer (effPeriod sawPeriod) clocks
            sawTimer <- t

            if sawEnabled && k > 0 then
                if sawStep < 0 || sawStep > 6 then
                    for _ in 1..k do
                        if sawStep = 6 then
                            sawAccum <- 0
                            sawStep <- 0
                        else
                            sawAccum <- (sawAccum + sawRate) &&& 0xFF
                            sawStep <- sawStep + 1
                elif sawStep + k <= 6 then
                    sawAccum <- (sawAccum + sawRate * k) &&& 0xFF
                    sawStep <- sawStep + k
                else
                    let q = (k - (6 - sawStep) - 1) % 7
                    sawAccum <- (sawRate * q) &&& 0xFF
                    sawStep <- q

    member _.Level: int =
        let p1 = pulseOut p1Enabled p1Mode p1Duty p1Volume p1Step
        let p2 = pulseOut p2Enabled p2Mode p2Duty p2Volume p2Step
        let saw = if sawEnabled then (sawAccum >>> 3) &&& 0x1F else 0
        p1 + p2 + saw

    member _.FullSnapshot() : Vrc6AudioFull =
        { P1Enabled = p1Enabled
          P1Mode = p1Mode
          P1Duty = p1Duty
          P1Volume = p1Volume
          P1Period = p1Period
          P1Timer = p1Timer
          P1Step = p1Step
          P2Enabled = p2Enabled
          P2Mode = p2Mode
          P2Duty = p2Duty
          P2Volume = p2Volume
          P2Period = p2Period
          P2Timer = p2Timer
          P2Step = p2Step
          SawEnabled = sawEnabled
          SawRate = sawRate
          SawPeriod = sawPeriod
          SawTimer = sawTimer
          SawAccum = sawAccum
          SawStep = sawStep
          SawHalf = sawHalf
          Halt = halt
          FreqShift = freqShift }

    member _.Restore(f: Vrc6AudioFull) =
        p1Enabled <- f.P1Enabled
        p1Mode <- f.P1Mode
        p1Duty <- f.P1Duty
        p1Volume <- f.P1Volume
        p1Period <- f.P1Period
        p1Timer <- f.P1Timer
        p1Step <- f.P1Step
        p2Enabled <- f.P2Enabled
        p2Mode <- f.P2Mode
        p2Duty <- f.P2Duty
        p2Volume <- f.P2Volume
        p2Period <- f.P2Period
        p2Timer <- f.P2Timer
        p2Step <- f.P2Step
        sawEnabled <- f.SawEnabled
        sawRate <- f.SawRate
        sawPeriod <- f.SawPeriod
        sawTimer <- f.SawTimer
        sawAccum <- f.SawAccum
        sawStep <- f.SawStep
        sawHalf <- f.SawHalf
        halt <- f.Halt
        freqShift <- f.FreqShift
