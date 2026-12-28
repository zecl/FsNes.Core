namespace FsNes.Core.Mapper

type BandaiFcgIrqFull =
    { Reload: int
      Counter: int
      Enabled: bool
      Pending: bool }

type BandaiFcgIrq(directCounter: bool) =

    let mutable latch = 0
    let mutable counter = 0
    let mutable counting = false
    let mutable pending = false

    let raiseWhenZero () =
        if counting && counter = 0 then
            pending <- true

    let writeByte (shift: int) (value: byte) =
        let mask = 0xFF <<< shift
        let bits = int value <<< shift

        if directCounter then
            counter <- (counter &&& (0xFFFF ^^^ mask)) ||| bits
        else
            latch <- (latch &&& (0xFFFF ^^^ mask)) ||| bits

    new() = BandaiFcgIrq(false)

    member _.SetLatchLo(value: byte) = writeByte 0 value

    member _.SetLatchHi(value: byte) = writeByte 8 value

    member _.SetControl(value: byte) =
        pending <- false

        if not directCounter then
            counter <- latch

        counting <- value &&& 0x01uy <> 0uy
        raiseWhenZero ()

    member _.TickCpuCycle() =
        if counting then
            counter <- (counter - 1) &&& 0xFFFF
            raiseWhenZero ()

    member _.QuietCycles =
        if counting then
            if counter = 0 then 0xFFFF else counter - 1
        else
            System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if counting then
            counter <- (counter - cycles) &&& 0xFFFF

    member _.Pending = pending

    member _.FullSnapshot() : BandaiFcgIrqFull =
        { Reload = latch
          Counter = counter
          Enabled = counting
          Pending = pending }

    member _.Restore(f: BandaiFcgIrqFull) =
        latch <- f.Reload
        counter <- f.Counter
        counting <- f.Enabled
        pending <- f.Pending
