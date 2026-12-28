namespace FsNes.Core.Mapper

type Mmc3IrqSnap =
    { Latch: int
      Counter: int
      Enabled: bool
      ReloadPending: bool
      Pending: bool }

type Mmc3IrqFull =
    { Latch: byte
      Counter: byte
      Enabled: bool
      ReloadPending: bool
      LastA12: bool
      Pending: bool
      LowCycles: int
      PendingFromSchedule: bool
      DelayRemaining: int }

type Mmc3Irq() =

    [<Literal>]
    let FilterCycles = 2

    let mutable latch = 0uy
    let mutable counter = 0uy
    let mutable enabled = false
    let mutable reloadPending = false
    let mutable lastA12 = false
    let mutable pending = false
    let mutable lowCycles = FilterCycles

    let mutable triggerDelay = 0
    let mutable delayRemaining = 0
    let mutable onlyOnReachingZero = false

    let clockCounter () =
        let reaches = counter <> 0uy || reloadPending

        if counter = 0uy || reloadPending then
            counter <- latch
            reloadPending <- false
        else
            counter <- counter - 1uy

        if counter = 0uy && enabled && (reaches || not onlyOnReachingZero) then
            if triggerDelay > 0 then
                delayRemaining <- triggerDelay
            else
                pending <- true

    member _.Snapshot() : Mmc3IrqSnap =
        { Latch = int latch
          Counter = int counter
          Enabled = enabled
          ReloadPending = reloadPending
          Pending = pending }

    member _.FullSnapshot() : Mmc3IrqFull =
        { Latch = latch
          Counter = counter
          Enabled = enabled
          ReloadPending = reloadPending
          LastA12 = lastA12
          Pending = pending
          LowCycles = lowCycles
          PendingFromSchedule = pending
          DelayRemaining = delayRemaining }

    member _.Restore(f: Mmc3IrqFull) =
        latch <- f.Latch
        counter <- f.Counter
        enabled <- f.Enabled
        reloadPending <- f.ReloadPending
        lastA12 <- f.LastA12
        pending <- f.Pending
        lowCycles <- f.LowCycles
        delayRemaining <- f.DelayRemaining

    member _.SetLatch(value: byte) = latch <- value

    member _.ScheduleReload() =
        reloadPending <- true
        counter <- 0uy

    member _.Disable() =
        enabled <- false
        pending <- false

    member _.Enable() = enabled <- true

    member _.Acknowledge() = pending <- false

    member _.Pending = pending

    member _.Enabled = enabled

#if !FABLE_COMPILER
    member _.ClocksUntilIrq =
        if triggerDelay > 0 || delayRemaining > 0 || counter = 0uy || reloadPending then
            1
        else
            int counter

    member _.ClockMany(n: int) =
        for _ in 1..n do
            clockCounter ()

#endif

    member _.TriggerDelay
        with get () = triggerDelay
        and set v = triggerDelay <- v

    member _.OnlyOnReachingZero
        with get () = onlyOnReachingZero
        and set v = onlyOnReachingZero <- v

    member _.Delaying = delayRemaining > 0

    member _.TickCpuCycle() =
        if delayRemaining > 0 then
            delayRemaining <- delayRemaining - 1

            if delayRemaining = 0 then
                pending <- true

    member _.TickPpu() =
        if not lastA12 then
            lowCycles <- lowCycles + 1

    member _.TickPpuMany(n: int) =
        if not lastA12 then
            lowCycles <- lowCycles + n

    member _.NotifyAddress(addr: uint16) =
        let a12 = addr &&& 0x1000us <> 0us

        if a12 && not lastA12 then
            if lowCycles >= FilterCycles then
                clockCounter ()
        elif not a12 && lastA12 then
            lowCycles <- 0

        lastA12 <- a12
