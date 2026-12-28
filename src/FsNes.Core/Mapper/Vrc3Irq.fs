namespace FsNes.Core.Mapper

type Vrc3IrqFull =
    { Latch: int
      Counter: int
      Mode8: bool
      Enabled: bool
      AckEnable: bool
      Pending: bool }

type Vrc3Irq() =

    let mutable latch = 0
    let mutable counter = 0
    let mutable mode8 = false
    let mutable enabled = false
    let mutable ackEnable = false
    let mutable pending = false

    let clockCounter () =
        if mode8 then
            let sc = ((counter &&& 0xFF) + 1) &&& 0xFF

            if sc = 0 then
                counter <- (counter &&& 0xFF00) ||| (latch &&& 0xFF)
                pending <- true
            else
                counter <- (counter &&& 0xFF00) ||| sc
        else
            let c = (counter + 1) &&& 0xFFFF

            if c = 0 then
                counter <- latch &&& 0xFFFF
                pending <- true
            else
                counter <- c

    member _.SetLatchNibble(index: int, value: byte) =
        let shift = index * 4
        latch <- (latch &&& (0xFFFF ^^^ (0xF <<< shift))) ||| ((int value &&& 0x0F) <<< shift)

    member _.SetControl(value: byte) =
        mode8 <- value &&& 0x04uy <> 0uy
        enabled <- value &&& 0x02uy <> 0uy
        ackEnable <- value &&& 0x01uy <> 0uy
        pending <- false

        if enabled then
            counter <- latch &&& 0xFFFF

    member _.Ack() =
        pending <- false
        enabled <- ackEnable

    member _.TickCpuCycle() =
        if enabled then
            clockCounter ()

    member _.QuietCycles =
        if not enabled then System.Int32.MaxValue
        elif mode8 then 0xFF - (counter &&& 0xFF)
        else 0xFFFF - (counter &&& 0xFFFF)

    member _.Advance(cycles: int) =
        if enabled then
            if mode8 then
                counter <- (counter &&& 0xFF00) ||| ((counter &&& 0xFF) + cycles)
            else
                counter <- counter + cycles

    member _.Pending = pending

    member _.FullSnapshot() : Vrc3IrqFull =
        { Latch = latch
          Counter = counter
          Mode8 = mode8
          Enabled = enabled
          AckEnable = ackEnable
          Pending = pending }

    member _.Restore(f: Vrc3IrqFull) =
        latch <- f.Latch
        counter <- f.Counter
        mode8 <- f.Mode8
        enabled <- f.Enabled
        ackEnable <- f.AckEnable
        pending <- f.Pending
