namespace FsNes.Core.Mapper

type Fme7IrqFull =
    { Counter: int
      CounterEnabled: bool
      IrqEnabled: bool
      Pending: bool }

type Fme7Irq() =

    let mutable counter = 0
    let mutable counterEnabled = false
    let mutable irqEnabled = false
    let mutable pending = false

    member _.SetControl(value: byte) =
        counterEnabled <- value &&& 0x80uy <> 0uy
        irqEnabled <- value &&& 0x01uy <> 0uy
        pending <- false

    member _.SetCounterLo(value: byte) =
        counter <- (counter &&& 0xFF00) ||| int value

    member _.SetCounterHi(value: byte) =
        counter <- (int value <<< 8) ||| (counter &&& 0x00FF)

    member _.TickCpuCycle() =
        if counterEnabled then
            let wraps = counter = 0
            counter <- (counter + 0xFFFF) &&& 0xFFFF

            if wraps && irqEnabled then
                pending <- true

    member _.QuietCycles =
        if counterEnabled && irqEnabled then
            counter
        else
            System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if counterEnabled then
            if irqEnabled && cycles > counter then
                pending <- true

            counter <- (counter - cycles) &&& 0xFFFF

    member _.Pending = pending

    member _.FullSnapshot() : Fme7IrqFull =
        { Counter = counter
          CounterEnabled = counterEnabled
          IrqEnabled = irqEnabled
          Pending = pending }

    member _.Restore(f: Fme7IrqFull) =
        counter <- f.Counter
        counterEnabled <- f.CounterEnabled
        irqEnabled <- f.IrqEnabled
        pending <- f.Pending
