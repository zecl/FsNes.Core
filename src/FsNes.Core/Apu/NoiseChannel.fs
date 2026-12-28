namespace FsNes.Core.Apu

module NoiseChannel =

    let periodTable =
        [| 4; 8; 16; 32; 64; 96; 128; 160; 202; 254; 380; 508; 762; 1016; 2034; 4068 |]

    type State =
        { mutable LengthHalt: bool
          mutable ConstantVolume: bool
          mutable Volume: int
          mutable Mode1: bool
          mutable TimerPeriod: int
          mutable TimerValue: int
          mutable Shift: int
          mutable Pending: int
          mutable LengthCounter: int
          mutable EnvelopeStart: bool
          mutable EnvelopeDivider: int
          mutable EnvelopeDecay: int
          mutable Enabled: bool }

    let initial () : State =
        { LengthHalt = false
          ConstantVolume = false
          Volume = 0
          Mode1 = false
          TimerPeriod = periodTable.[0]
          TimerValue = 0
          Shift = 1
          Pending = 0
          LengthCounter = 0
          EnvelopeStart = false
          EnvelopeDivider = 0
          EnvelopeDecay = 0
          Enabled = false }

    let private shiftMany (s: State) (count: int) : unit =
        let tap = if s.Mode1 then 6 else 1
        let most = 15 - tap
        let mutable left = count
        let mutable r = s.Shift

        while left > 0 do
            let k = if left < most then left else most
            let feedback = (r ^^^ (r >>> tap)) &&& ((1 <<< k) - 1)
            r <- (r >>> k) ||| (feedback <<< (15 - k))
            left <- left - k

        s.Shift <- r

    let settle (s: State) : unit =
        if s.Pending > 0 then
            let count = s.Pending
            s.Pending <- 0
            shiftMany s count

    let shift (s: State) : int =
        settle s
        s.Shift

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private defer (s: State) (count: int) : unit =
        let pending = s.Pending + count

        if pending >= 0x100000 then
            s.Pending <- 0
            shiftMany s pending
        else
            s.Pending <- pending

    let writeAt (clockNext: bool) (s: State) (offset: int) (value: byte) : State =
        match offset with
        | 0 ->
            let halt = value &&& 0x20uy <> 0uy
            s.LengthCounter <- LengthCounter.haltWritten clockNext s.LengthCounter s.LengthHalt halt
            s.LengthHalt <- halt
            s.ConstantVolume <- value &&& 0x10uy <> 0uy
            s.Volume <- int (value &&& 0x0Fuy)
            s
        | 2 ->
            settle s
            s.Mode1 <- value &&& 0x80uy <> 0uy
            s.TimerPeriod <- periodTable.[int (value &&& 0x0Fuy)]
            s
        | 3 ->
            if s.Enabled then
                s.LengthCounter <- LengthCounter.reloadWritten clockNext s.LengthCounter s.LengthHalt value

            s.EnvelopeStart <- true
            s
        | _ -> s

    let write (s: State) (offset: int) (value: byte) : State = writeAt false s offset value

    let setEnabled (s: State) (enabled: bool) : State =
        s.Enabled <- enabled

        if not enabled then
            s.LengthCounter <- 0

        s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let step (s: State) (shift: int) : int =
        let tap = if s.Mode1 then 6 else 1
        (shift >>> 1) ||| (((shift ^^^ (shift >>> tap)) &&& 1) <<< 14)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let apuPeriod (s: State) : int = max 1 (s.TimerPeriod / 2)

    let clockTimer (s: State) : State =
        if s.TimerValue = 0 then
            s.TimerValue <- apuPeriod s - 1
            defer s 1
            s
        else
            s.TimerValue <- s.TimerValue - 1
            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let clockTimerMany (s: State) (clocks: int) : unit =
        if clocks <= s.TimerValue then
            s.TimerValue <- s.TimerValue - clocks
        else
            let past = clocks - s.TimerValue - 1
            let period = apuPeriod s
            let more = past / period
            s.TimerValue <- period - 1 - (past - more * period)
            defer s (more + 1)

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

    let clockLength (s: State) : State =
        if s.LengthCounter > 0 && not s.LengthHalt then
            s.LengthCounter <- s.LengthCounter - 1
            s
        else
            s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let silent (s: State) : bool = s.LengthCounter = 0 || not s.Enabled

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let level (s: State) : int =
        if silent s then 0
        elif s.ConstantVolume then s.Volume
        else s.EnvelopeDecay

    let output (s: State) : int =
        if (shift s &&& 1) = 1 then 0 else level s
