namespace FsNes.Core.Apu

module TriangleChannel =

    let private sequence =
        [| 15
           14
           13
           12
           11
           10
           9
           8
           7
           6
           5
           4
           3
           2
           1
           0
           0
           1
           2
           3
           4
           5
           6
           7
           8
           9
           10
           11
           12
           13
           14
           15 |]

    type State =
        { mutable LengthHalt: bool
          mutable LinearReloadValue: int
          mutable LinearReload: bool
          mutable LinearCounter: int
          mutable TimerPeriod: int
          mutable TimerValue: int
          mutable SequenceStep: int
          mutable LengthCounter: int
          mutable Enabled: bool }

    let initial () : State =
        { LengthHalt = false
          LinearReloadValue = 0
          LinearReload = false
          LinearCounter = 0
          TimerPeriod = 0
          TimerValue = 0
          SequenceStep = 0
          LengthCounter = 0
          Enabled = false }

    let writeAt (clockNext: bool) (s: State) (offset: int) (value: byte) : State =
        match offset with
        | 0 ->
            let halt = value &&& 0x80uy <> 0uy
            s.LengthCounter <- LengthCounter.haltWritten clockNext s.LengthCounter s.LengthHalt halt
            s.LengthHalt <- halt
            s.LinearReloadValue <- int (value &&& 0x7Fuy)
            s
        | 2 ->
            s.TimerPeriod <- (s.TimerPeriod &&& 0x700) ||| int value
            s
        | 3 ->
            s.TimerPeriod <- (s.TimerPeriod &&& 0x0FF) ||| ((int value &&& 0x7) <<< 8)

            if s.Enabled then
                s.LengthCounter <- LengthCounter.reloadWritten clockNext s.LengthCounter s.LengthHalt value

            s.LinearReload <- true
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
            let advance = s.LengthCounter > 0 && s.LinearCounter > 0
            s.TimerValue <- s.TimerPeriod

            if advance then
                s.SequenceStep <- (s.SequenceStep + 1) &&& 31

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

            if s.LengthCounter > 0 && s.LinearCounter > 0 then
                s.SequenceStep <- (s.SequenceStep + wraps) &&& 31
        else
            s.TimerValue <- s.TimerValue - clocks
#endif

    let clockLinear (s: State) : State =
        let counter =
            if s.LinearReload then s.LinearReloadValue
            elif s.LinearCounter > 0 then s.LinearCounter - 1
            else 0

        let reload = if s.LengthHalt then s.LinearReload else false

        s.LinearCounter <- counter
        s.LinearReload <- reload
        s

    let clockLength (s: State) : State =
        if s.LengthCounter > 0 && not s.LengthHalt then
            s.LengthCounter <- s.LengthCounter - 1
            s
        else
            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let output (s: State) : int =
        if s.TimerPeriod < 2 then 0 else sequence.[s.SequenceStep]

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let sounds (s: State) : bool =
        s.TimerPeriod >= 2 && s.LengthCounter > 0 && s.LinearCounter > 0
