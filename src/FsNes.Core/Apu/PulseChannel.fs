namespace FsNes.Core.Apu

module PulseChannel =

    let private dutyTable =
        [| [| 0uy; 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
           [| 0uy; 1uy; 1uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
           [| 0uy; 1uy; 1uy; 1uy; 1uy; 0uy; 0uy; 0uy |]
           [| 1uy; 0uy; 0uy; 1uy; 1uy; 1uy; 1uy; 1uy |] |]

    type State =
        { mutable Duty: int
          mutable LengthHalt: bool
          mutable ConstantVolume: bool
          mutable Volume: int
          mutable SweepEnabled: bool
          mutable SweepPeriod: int
          mutable SweepNegate: bool
          mutable SweepShift: int
          mutable SweepReload: bool
          mutable SweepDivider: int
          mutable TimerPeriod: int
          mutable TimerValue: int
          mutable DutyStep: int
          mutable LengthCounter: int
          mutable EnvelopeStart: bool
          mutable EnvelopeDivider: int
          mutable EnvelopeDecay: int
          mutable Enabled: bool
          mutable IsPulse1: bool }

    let initial (isPulse1: bool) : State =
        { Duty = 0
          LengthHalt = false
          ConstantVolume = false
          Volume = 0
          SweepEnabled = false
          SweepPeriod = 0
          SweepNegate = false
          SweepShift = 0
          SweepReload = false
          SweepDivider = 0
          TimerPeriod = 0
          TimerValue = 0
          DutyStep = 0
          LengthCounter = 0
          EnvelopeStart = false
          EnvelopeDivider = 0
          EnvelopeDecay = 0
          Enabled = false
          IsPulse1 = isPulse1 }

    let writeAt (clockNext: bool) (s: State) (offset: int) (value: byte) : State =
        match offset with
        | 0 ->
            s.Duty <- int (value >>> 6) &&& 0x3
            let halt = value &&& 0x20uy <> 0uy
            s.LengthCounter <- LengthCounter.haltWritten clockNext s.LengthCounter s.LengthHalt halt
            s.LengthHalt <- halt
            s.ConstantVolume <- value &&& 0x10uy <> 0uy
            s.Volume <- int (value &&& 0x0Fuy)
            s
        | 1 ->
            s.SweepEnabled <- value &&& 0x80uy <> 0uy
            s.SweepPeriod <- int (value >>> 4) &&& 0x7
            s.SweepNegate <- value &&& 0x08uy <> 0uy
            s.SweepShift <- int (value &&& 0x07uy)
            s.SweepReload <- true
            s
        | 2 ->
            s.TimerPeriod <- (s.TimerPeriod &&& 0x700) ||| int value
            s
        | 3 ->
            s.TimerPeriod <- (s.TimerPeriod &&& 0x0FF) ||| ((int value &&& 0x7) <<< 8)

            if s.Enabled then
                s.LengthCounter <- LengthCounter.reloadWritten clockNext s.LengthCounter s.LengthHalt value

            s.DutyStep <- 0
            s.EnvelopeStart <- true
            s
        | _ -> s

    let write (s: State) (offset: int) (value: byte) : State = writeAt false s offset value

    let setEnabled (s: State) (enabled: bool) : State =
        s.Enabled <- enabled

        if not enabled then
            s.LengthCounter <- 0

        s

    let clockTimer (s: State) : State =
        if s.TimerValue = 0 then
            s.TimerValue <- s.TimerPeriod
            s.DutyStep <- (s.DutyStep + 1) &&& 7
            s
        else
            s.TimerValue <- s.TimerValue - 1
            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let clockTimerMany (s: State) (clocks: int) : unit =
#if FABLE_COMPILER
        let mutable m = clocks

        while m > s.TimerValue do
            m <- m - s.TimerValue - 1
            s.TimerValue <- 0
            clockTimer s |> ignore

        s.TimerValue <- s.TimerValue - m
#else
        if clocks > s.TimerValue then
            let m = clocks - s.TimerValue - 1
            let p = s.TimerPeriod + 1
            let wraps = 1 + m / p
            s.TimerValue <- s.TimerPeriod - m % p
            s.DutyStep <- (s.DutyStep + wraps) &&& 7
        else
            s.TimerValue <- s.TimerValue - clocks
#endif

    let clockEnvelope (s: State) : State =
        if s.EnvelopeStart then
            s.EnvelopeStart <- false
            s.EnvelopeDecay <- 15
            s.EnvelopeDivider <- s.Volume
            s
        elif s.EnvelopeDivider = 0 then
            let decay =
                if s.EnvelopeDecay = 0 then
                    (if s.LengthHalt then 15 else 0)
                else
                    s.EnvelopeDecay - 1

            s.EnvelopeDivider <- s.Volume
            s.EnvelopeDecay <- decay
            s
        else
            s.EnvelopeDivider <- s.EnvelopeDivider - 1
            s

    let sweepTarget (s: State) : int =
        let change = s.TimerPeriod >>> s.SweepShift

        if s.SweepNegate then
            if s.IsPulse1 then
                s.TimerPeriod - change - 1
            else
                s.TimerPeriod - change
        else
            s.TimerPeriod + change

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let sweepMuted (s: State) : bool =
        s.TimerPeriod < 8 || sweepTarget s > 0x7FF

    let clockLength (s: State) : State =
        if s.LengthCounter > 0 && not s.LengthHalt then
            s.LengthCounter <- s.LengthCounter - 1
            s
        else
            s

    let clockSweep (s: State) : State =
        let apply =
            s.SweepDivider = 0 && s.SweepEnabled && s.SweepShift > 0 && not (sweepMuted s)

        if apply then
            s.TimerPeriod <- sweepTarget s

        let divider', reload' =
            if s.SweepDivider = 0 || s.SweepReload then
                s.SweepPeriod, false
            else
                s.SweepDivider - 1, s.SweepReload

        s.SweepDivider <- divider'
        s.SweepReload <- reload'
        s

    let duty (s: State) : int =
        int (FsNes.Core.FastArray.itemUnchecked s.DutyStep (FsNes.Core.FastArray.itemUnchecked s.Duty dutyTable))

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let silent (s: State) : bool = s.LengthCounter = 0 || not s.Enabled

    let outputUnswept (s: State) : int =
        if silent s then 0
        elif s.ConstantVolume then s.Volume * duty s
        else s.EnvelopeDecay * duty s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let level (s: State) : int =
        if silent s then 0
        elif sweepMuted s then 0
        elif s.ConstantVolume then s.Volume
        else s.EnvelopeDecay

    let output (s: State) : int = if duty s = 0 then 0 else level s
