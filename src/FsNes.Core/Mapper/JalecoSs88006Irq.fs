namespace FsNes.Core.Mapper

type JalecoSs88006IrqFull =
    { Reload: int
      Counter: int
      Enabled: bool
      CounterMask: int
      Pending: bool }

type JalecoSs88006Irq() =

    let mutable reload = 0
    let mutable counter = 0
    let mutable counting = false
    let mutable width = 0xFFFF
    let mutable pending = false

    let widthOf (value: byte) : int =
        if value &&& 0x08uy <> 0uy then 0x000F
        elif value &&& 0x04uy <> 0uy then 0x00FF
        elif value &&& 0x02uy <> 0uy then 0x0FFF
        else 0xFFFF

    member _.SetReloadNibble(index: int, value: byte) =
        let shift = index * 4
        reload <- (reload &&& (0xFFFF ^^^ (0xF <<< shift))) ||| ((int value &&& 0x0F) <<< shift)

    member _.Reload() =
        counter <- reload
        pending <- false

    member _.SetControl(value: byte) =
        counting <- value &&& 0x01uy <> 0uy
        width <- widthOf value
        pending <- false

    member _.TickCpuCycle() =
        if counting then
            let low = counter &&& width
            let kept = counter &&& (0xFFFF ^^^ width)
            counter <- kept ||| ((low + width) &&& width)

            if low = 0 then
                pending <- true

    member _.QuietCycles =
        if counting then
            counter &&& width
        else
            System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if counting then
            counter <- (counter &&& (0xFFFF ^^^ width)) ||| ((counter &&& width) - cycles)

    member _.Pending = pending

    member _.FullSnapshot() : JalecoSs88006IrqFull =
        { Reload = reload
          Counter = counter
          Enabled = counting
          CounterMask = width
          Pending = pending }

    member _.Restore(f: JalecoSs88006IrqFull) =
        reload <- f.Reload
        counter <- f.Counter
        counting <- f.Enabled
        width <- f.CounterMask
        pending <- f.Pending
