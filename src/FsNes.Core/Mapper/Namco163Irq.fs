namespace FsNes.Core.Mapper

type Namco163IrqFull =
    { Counter: int
      Enabled: bool
      Pending: bool }

type Namco163Irq() =

    let mutable counter = 0
    let mutable enabled = false
    let mutable pending = false

    member _.SetCounterLow(value: byte) =
        counter <- (counter &&& 0x7F00) ||| int value
        pending <- false

    member _.SetCounterHigh(value: byte) =
        counter <- (counter &&& 0x00FF) ||| ((int value &&& 0x7F) <<< 8)
        enabled <- value &&& 0x80uy <> 0uy
        pending <- false

    member _.ReadCounterLow() : byte = byte (counter &&& 0xFF)

    member _.ReadCounterHigh() : byte =
        byte (((counter >>> 8) &&& 0x7F) ||| (if enabled then 0x80 else 0))

    member _.TickCpuCycle() =
        if enabled && counter < 0x7FFF then
            counter <- (counter + 1) &&& 0x7FFF

            if counter = 0x7FFF then
                pending <- true

    member _.QuietCycles =
        if enabled && counter < 0x7FFF then
            0x7FFF - counter - 1
        else
            System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if enabled && counter < 0x7FFF then
            counter <- min 0x7FFF (counter + cycles)

            if counter = 0x7FFF then
                pending <- true

    member _.Pending = pending

    member _.FullSnapshot() : Namco163IrqFull =
        { Counter = counter
          Enabled = enabled
          Pending = pending }

    member _.Restore(f: Namco163IrqFull) =
        counter <- f.Counter
        enabled <- f.Enabled
        pending <- f.Pending
