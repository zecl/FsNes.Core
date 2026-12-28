namespace FsNes.Core.Apu

module DmcChannel =

    let rateTable =
        [| 428
           380
           340
           320
           286
           254
           226
           214
           190
           160
           142
           128
           106
           84
           72
           54 |]

    type State =
        { mutable IrqEnabled: bool
          mutable Loop: bool
          mutable RatePeriod: int
          mutable RateValue: int
          mutable OutputLevel: int
          mutable SampleAddress: int
          mutable BytesRemaining: int
          mutable StartAddress: int
          mutable StartLength: int
          mutable SampleBuffer: int
          mutable ShiftReg: int
          mutable BitsRemaining: int
          mutable Silence: bool
          mutable Irq: bool
          mutable Enabled: bool
          mutable DmaDelay: int
          mutable StopPlan: int
          mutable LateDma: int }

    [<Literal>]
    let LateAbort = 1

    [<Literal>]
    let LateFull = 2

    [<Literal>]
    let private ExplicitStopPlan = 0b01_01_10

    [<Literal>]
    let private ImplicitStopPlan = 0b01_00_11

    [<Literal>]
    let private JustFilled = 0b11

    let initial () : State =
        { IrqEnabled = false
          Loop = false
          RatePeriod = rateTable.[0]
          RateValue = rateTable.[0]
          OutputLevel = 0
          SampleAddress = 0xC000
          BytesRemaining = 0
          StartAddress = 0xC000
          StartLength = 0
          SampleBuffer = -1
          ShiftReg = 0
          BitsRemaining = 0
          Silence = true
          Irq = false
          Enabled = false
          DmaDelay = 0
          StopPlan = 0
          LateDma = 0 }

    let write (s: State) (offset: int) (value: byte) : State =
        match offset with
        | 0 ->
            let irqEnabled = value &&& 0x80uy <> 0uy
            s.IrqEnabled <- irqEnabled
            s.Loop <- value &&& 0x40uy <> 0uy
            s.RatePeriod <- rateTable.[int (value &&& 0x0Fuy)]

            if not irqEnabled then
                s.Irq <- false

            s
        | 1 ->
            s.OutputLevel <- int (value &&& 0x7Fuy)
            s
        | 2 ->
            s.StartAddress <- 0xC000 + (int value <<< 6)
            s
        | 3 ->
            s.StartLength <- (int value <<< 4) + 1
            s
        | _ -> s

    let setEnabled (s: State) (enabled: bool) (evenCycle: bool) : State =
        if enabled then
            s.Enabled <- true

            if s.BytesRemaining = 0 then
                s.SampleAddress <- s.StartAddress
                s.BytesRemaining <- s.StartLength
                s.DmaDelay <- if evenCycle then 4 else 3

            s
        else
            s.Enabled <- false

            if s.BytesRemaining > 0 then
                if s.SampleBuffer < 0 && s.DmaDelay = 0 then
                    s.LateDma <- LateFull
                else
                    s.StopPlan <- ExplicitStopPlan

            s.BytesRemaining <- 0
            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let needsByte (s: State) : bool =
        s.DmaDelay = 0
        && s.SampleBuffer < 0
        && (s.BytesRemaining > 0 || s.LateDma = LateFull)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let aborts (s: State) : bool = s.LateDma = LateAbort

    let currentAddress (s: State) : uint16 = uint16 s.SampleAddress

    let provideByte (s: State) (b: byte) : State =
        let addr' =
            if s.SampleAddress = 0xFFFF then
                0x8000
            else
                s.SampleAddress + 1

        let late = s.BytesRemaining = 0
        let bytes' = max 0 (s.BytesRemaining - 1)

        s.SampleBuffer <- int b
        s.SampleAddress <- addr'
        s.BytesRemaining <- bytes'
        s.LateDma <- 0
        s.StopPlan <- JustFilled

        if bytes' = 0 && not late then
            if s.Loop then
                s.SampleAddress <- s.StartAddress
                s.BytesRemaining <- s.StartLength
                s
            else
                s.StopPlan <- ImplicitStopPlan

                if s.IrqEnabled then
                    s.Irq <- true

                s
        else
            s

    let clockTimer (s: State) : State =
        if s.DmaDelay > 0 then
            s.DmaDelay <- s.DmaDelay - 1

        let plan = s.StopPlan &&& 3
        s.StopPlan <- s.StopPlan >>> 2

        if s.LateDma = LateAbort then
            s.LateDma <- 0

        let rv = s.RateValue - 1

        if rv > 0 then
            s.RateValue <- rv
            s
        else
            let output =
                if s.Silence then
                    s.OutputLevel
                elif s.ShiftReg &&& 1 = 1 then
                    if s.OutputLevel <= 125 then
                        s.OutputLevel + 2
                    else
                        s.OutputLevel
                else if s.OutputLevel >= 2 then
                    s.OutputLevel - 2
                else
                    s.OutputLevel

            s.RateValue <- s.RatePeriod
            s.OutputLevel <- output
            s.ShiftReg <- s.ShiftReg >>> 1
            s.BitsRemaining <- s.BitsRemaining - 1

            if s.BitsRemaining <= 0 then
                if s.SampleBuffer < 0 || plan = JustFilled then
                    s.BitsRemaining <- 8
                    s.Silence <- true
                else
                    s.BitsRemaining <- 8
                    s.Silence <- false
                    s.ShiftReg <- s.SampleBuffer
                    s.SampleBuffer <- -1

                    if s.BytesRemaining = 0 then
                        s.LateDma <- plan

            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private skipLate (s: State) (clocks: int) : unit =
        if clocks > 0 && (s.StopPlan ||| s.LateDma) <> 0 then
            s.StopPlan <- s.StopPlan >>> (2 * min clocks 8)

            if s.LateDma = LateAbort then
                s.LateDma <- 0

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let nextChange (s: State) : int = max 1 s.RateValue

    let nextReload (s: State) : int =
        max 1 s.RateValue + (max 1 (min 8 s.BitsRemaining) - 1) * s.RatePeriod

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let skip (s: State) (clocks: int) : unit =
        s.DmaDelay <- max 0 (s.DmaDelay - clocks)
        skipLate s clocks
        s.RateValue <- s.RateValue - clocks

    let output (s: State) : int = s.OutputLevel
