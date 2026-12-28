namespace FsNes.Core.Mapper

type IremH3001IrqFull =
    { Counter: int
      Reload: int
      Enabled: bool
      Pending: bool }

type IremH3001Irq() =

    let mutable counter = 0
    let mutable reload = 0
    let mutable enabled = false
    let mutable pending = false

    member _.SetEnable(value: byte) =
        enabled <- value &&& 0x80uy <> 0uy
        pending <- false

    member _.ReloadCounter() =
        counter <- reload
        pending <- false

    member _.SetReloadHi(value: byte) =
        reload <- (int value <<< 8) ||| (reload &&& 0x00FF)

    member _.SetReloadLo(value: byte) =
        reload <- (reload &&& 0xFF00) ||| int value

    member _.TickCpuCycle() =
        if enabled && counter > 0 then
            counter <- counter - 1

            if counter = 0 then
                pending <- true

    member _.QuietCycles =
        if enabled && counter > 0 then
            counter - 1
        else
            System.Int32.MaxValue

    member _.Advance(cycles: int) =
        if enabled && counter > 0 then
            counter <- counter - cycles

    member _.Pending = pending

    member _.FullSnapshot() : IremH3001IrqFull =
        { Counter = counter
          Reload = reload
          Enabled = enabled
          Pending = pending }

    member _.Restore(f: IremH3001IrqFull) =
        counter <- f.Counter
        reload <- f.Reload
        enabled <- f.Enabled
        pending <- f.Pending
