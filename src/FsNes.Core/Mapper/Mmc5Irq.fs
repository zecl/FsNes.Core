namespace FsNes.Core.Mapper

type Mmc5IrqFull =
    { Compare: int
      Enabled: bool
      Pending: bool }

type Mmc5Irq() =

    let mutable compare = 0
    let mutable enabled = false
    let mutable pending = false

    member _.SetCompare(value: byte) : unit = compare <- int value

    member _.SetEnable(value: byte) : unit = enabled <- (value &&& 0x80uy <> 0uy)

    member _.ClockScanline(scanline: int) : unit =
        if enabled && scanline = compare then
            pending <- true

    member _.Pending: bool = pending

    member _.ArmedLine: int = if enabled && not pending then compare else -1

    member _.Ack() : unit = pending <- false

    member _.FullSnapshot() : Mmc5IrqFull =
        { Compare = compare
          Enabled = enabled
          Pending = pending }

    member _.Restore(f: Mmc5IrqFull) : unit =
        compare <- f.Compare
        enabled <- f.Enabled
        pending <- f.Pending
