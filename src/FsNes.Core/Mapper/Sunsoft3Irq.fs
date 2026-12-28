namespace FsNes.Core.Mapper

type Sunsoft3IrqFull =
    { Counter: int
      Latch: bool
      Enabled: bool
      Pending: bool }

type Sunsoft3Irq() =

    let mutable counter = 0
    let mutable lowNext = false
    let mutable counting = false
    let mutable pending = false

    member _.WriteCounter(value: byte) =
        counter <-
            if lowNext then
                (counter &&& 0xFF00) ||| int value
            else
                (int value <<< 8) ||| (counter &&& 0x00FF)

        lowNext <- not lowNext

    member _.SetControl(value: byte) =
        counting <- value &&& 0x10uy <> 0uy
        lowNext <- false

    member _.Acknowledge() = pending <- false

    member _.TickCpuCycle() =
        if counting then
            let wraps = counter = 0
            counter <- (counter + 0xFFFF) &&& 0xFFFF

            if wraps then
                counting <- false
                pending <- true

    member _.QuietCycles = if counting then counter else System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if counting then
            counter <- counter - cycles

    member _.Pending = pending

    member _.FullSnapshot() : Sunsoft3IrqFull =
        { Counter = counter
          Latch = lowNext
          Enabled = counting
          Pending = pending }

    member _.Restore(f: Sunsoft3IrqFull) =
        counter <- f.Counter
        lowNext <- f.Latch
        counting <- f.Enabled
        pending <- f.Pending
