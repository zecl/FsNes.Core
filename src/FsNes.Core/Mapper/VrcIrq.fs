namespace FsNes.Core.Mapper

type VrcIrqFull =
    { Latch: byte
      Counter: byte
      Prescaler: int
      Enabled: bool
      CycleMode: bool
      AckEnable: bool
      Pending: bool }

type VrcIrq() =

    [<Literal>]
    let PrescalerPeriod = 341

    let mutable latch = 0uy
    let mutable counter = 0uy
    let mutable prescaler = PrescalerPeriod
    let mutable enabled = false
    let mutable cycleMode = false
    let mutable ackEnable = false
    let mutable pending = false

    let clockCounter () =
        if counter = 0xFFuy then
            counter <- latch
            pending <- true
        else
            counter <- counter + 1uy

    member _.SetLatchLo(value: byte) =
        latch <- (latch &&& 0xF0uy) ||| (value &&& 0x0Fuy)

    member _.SetLatchHi(value: byte) =
        latch <- (latch &&& 0x0Fuy) ||| ((value &&& 0x0Fuy) <<< 4)

    member _.SetLatch(value: byte) = latch <- value

    member _.SetControl(value: byte) =
        cycleMode <- value &&& 0x04uy <> 0uy
        ackEnable <- value &&& 0x01uy <> 0uy
        enabled <- value &&& 0x02uy <> 0uy
        pending <- false

        if enabled then
            counter <- latch
            prescaler <- PrescalerPeriod

    member _.Ack() =
        pending <- false
        enabled <- ackEnable

    member _.TickCpuCycle() =
        if enabled then
            if cycleMode then
                clockCounter ()
            else
                prescaler <- prescaler - 3

                if prescaler <= 0 then
                    prescaler <- prescaler + PrescalerPeriod
                    clockCounter ()

    member _.QuietCycles =
        if not enabled then
            System.Int32.MaxValue
        else
            let clocks = 0x100 - int counter

            if cycleMode then
                clocks - 1
            elif prescaler <= 0 then
                0
            else
                (prescaler + PrescalerPeriod * (clocks - 1) + 2) / 3 - 1

    member _.Advance(cycles: int) =
        if enabled then
            if cycleMode then
                counter <- counter + byte cycles
            else
                let total = prescaler - 3 * cycles

                if total <= 0 then
                    let clocks = -total / PrescalerPeriod + 1
                    prescaler <- total + PrescalerPeriod * clocks
                    counter <- counter + byte clocks
                else
                    prescaler <- total

    member _.Pending = pending

    member _.FullSnapshot() : VrcIrqFull =
        { Latch = latch
          Counter = counter
          Prescaler = prescaler
          Enabled = enabled
          CycleMode = cycleMode
          AckEnable = ackEnable
          Pending = pending }

    member _.Restore(f: VrcIrqFull) =
        latch <- f.Latch
        counter <- f.Counter
        prescaler <- f.Prescaler
        enabled <- f.Enabled
        cycleMode <- f.CycleMode
        ackEnable <- f.AckEnable
        pending <- f.Pending
