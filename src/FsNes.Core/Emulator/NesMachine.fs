namespace FsNes.Core.Emulator

open FsNes.Core.Apu
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Cpu
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Input

[<NoComparison; NoEquality>]
type NesMachine =
    private
        { mutable Cpu: CpuState
          mutable Bus: BusState
          Ctx: CpuStepContext
          Settled: byte[]
          mutable HasSettled: bool }

[<Sealed>]
type RamView(bytes: byte[]) =
    member _.Item
        with get (address: int): byte = bytes.[address]

    member _.Length = bytes.Length

    member _.CopyTo(sourceIndex: int, destination: byte[], destinationIndex: int, length: int) : unit =
        Array.blit bytes sourceIndex destination destinationIndex length

#if !FABLE_COMPILER
[<Sealed; AllowNullLiteral>]
type IdleWatch() =
    member val Pc = -1 with get, set
    member val A = 0uy with get, set
    member val X = 0uy with get, set
    member val Y = 0uy with get, set
    member val P = 0uy with get, set
    member val SP = 0uy with get, set
    member val IrqPending = false with get, set
    member val Cycles = 0.0 with get, set
    member val Taint = 0 with get, set
    member val PollTaint = 0 with get, set
    member val Steps = 0 with get, set
    member val Wait = 64 with get, set
    member val NextStart = 0.0 with get, set
    member val Skips = 0 with get, set
    member val LoopNotes: int[] = Array.zeroCreate QuietCpu.LoopNotes with get

#endif
module NesMachine =

    let cpu machine = machine.Cpu

    let ppu machine = machine.Bus.Ppu

    let frameCount (machine: NesMachine) : uint64 = machine.Bus.PpuLive.FrameCount

    let setPpuCatchUp (on: bool) (machine: NesMachine) : unit =
        machine.Bus.CatchUpPpu()
        machine.Bus.PpuDeferred <- on && not (Mapper.observesPpu machine.Bus.Mapper)

    let ppuDeferred (machine: NesMachine) : bool = machine.Bus.PpuDeferred

    let busTap machine = machine.Bus.Tap
    let cheats machine = machine.Bus.Cheats

    let apu machine = machine.Bus.Apu

    let setApuCatchUp (on: bool) (machine: NesMachine) : unit =
        if not on then
            machine.Bus.Apu |> ignore

        machine.Bus.ApuDeferred <- on

    let apuDeferred machine = machine.Bus.ApuDeferred

    let mapper machine =
        machine.Bus.Settle()
        machine.Bus.Mapper

    let cartridge machine = machine.Bus.Cartridge


    let trySaveBattery (machine: NesMachine) : byte[] option =
        match mapper machine with
        | Bandai(s, _, _) when s.Variant = BandaiFcg.Lz93d50Sram -> Some(Array.copy (cartridge machine).PrgRam)
        | Bandai(_, _, eeprom) -> Some(eeprom.SnapshotMemory())
        | _ ->
            let cart = cartridge machine

            if cart.Header.HasBattery then
                Some(Array.copy cart.PrgRam)
            else
                None

    let tryLoadBattery (machine: NesMachine) (bytes: byte[]) : bool =
        match mapper machine with
        | Bandai(s, _, _) when s.Variant = BandaiFcg.Lz93d50Sram ->
            let cart = cartridge machine
            Array.blit bytes 0 cart.PrgRam 0 (min bytes.Length cart.PrgRam.Length)
            true
        | Bandai(_, _, eeprom) ->
            eeprom.LoadMemory bytes
            true
        | _ ->
            let cart = cartridge machine

            if cart.Header.HasBattery then
                Array.blit bytes 0 cart.PrgRam 0 (min bytes.Length cart.PrgRam.Length)
                true
            else
                false

    let mmc3Irq machine =
        machine.Bus.CatchUpPpu()
        machine.Bus.Irq

    let chrLatch machine = Mapper.chrLatch machine.Bus.Mapper

    let ppuBus machine =
        machine.Bus.CatchUpPpu()
        machine.Bus.PpuBus

    let setSkipPixels (machine: NesMachine) (skip: bool) : unit =
        machine.Bus.CatchUpPpu()
        machine.Bus.PpuBus.SkipPixels <- skip && not machine.Bus.Zapper.Attached

    let ram machine = machine.Bus.Ram

    let ramView machine = RamView machine.Bus.Ram

    let settledRam machine =
        RamView(
            if machine.HasSettled then
                machine.Settled
            else
                machine.Bus.Ram
        )

    let forgetSettled (machine: NesMachine) : unit =
        machine.Bus.Sync.NmiDepth <- 0
        machine.HasSettled <- false

    let controllers machine = machine.Bus.Controllers

    let sync machine =
        machine.Bus.CatchUpPpu()
        machine.Bus.Sync

    let withDynamic
        (cpu: CpuState)
        (ppu: PpuState)
        (mapper: MapperState)
        (apu: ApuState)
        (sync: CpuPpuSync)
        (machine: NesMachine)
        : NesMachine =
        machine.Cpu <- cpu
        machine.Bus.Ppu <- ppu
        machine.Bus.Mapper <- mapper
        machine.Bus.Apu <- apu
        machine.Bus.Sync <- sync
        machine.Bus.Sync.NmiDepth <- 0
        machine.HasSettled <- false
        machine

    let drainAudio (machine: NesMachine) : NesMachine * int16[] =
        let apu', samples = Apu.drainPcm machine.Bus.Apu

        machine.Bus.Apu <- apu'
        machine, samples

    let drainAudioWithStems (machine: NesMachine) : NesMachine * int16[] * int16[] =
        let apu', samples, stems = Apu.drainPcmWithStems machine.Bus.Apu

        machine.Bus.Apu <- apu'
        machine, samples, stems

    let withStems (on: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Apu <- Apu.setStems on machine.Bus.Apu
        machine

    let read machine address =
        let _, value = Bus.read machine.Bus address
        value

    let peek machine address = Bus.peek machine.Bus address

    let poke (machine: NesMachine) (address: uint16) (value: byte) : bool = Bus.poke machine.Bus address value

    let write (machine: NesMachine) (address: uint16) (value: byte) : unit =
        machine.Bus <- Bus.write machine.Bus address value

    let idle (machine: NesMachine) (cycles: int) : unit =
        let bus' = Bus.beginCpuStep machine.Bus machine.Cpu.PC false
        machine.Bus <- Bus.endCpuStep bus' cycles
        machine.Cpu.Cycles <- machine.Cpu.Cycles + float cycles

    let withCpu (cpu: CpuState) (machine: NesMachine) : NesMachine =
        machine.Cpu <- cpu
        machine

    let withAudibleMask (mask: AudibleMask) (machine: NesMachine) : NesMachine =
        machine.Bus.Apu.AudibleMask <- mask
        machine

    let enterNestestAutoMode (machine: NesMachine) : NesMachine =
        withCpu
            { CpuState.create () with
                PC = 0xC000us }
            machine

    let setInput (machine: NesMachine) (player: int) (buttons: byte) : unit = Bus.setInput machine.Bus player buttons

    let input (machine: NesMachine) (player: int) : byte =
        machine.Bus.Controllers.[player].Buttons

    let setHyperShot (player: int) (run: bool) (jump: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.HyperShot <- HyperShot.setInput player run jump machine.Bus.HyperShot
        machine

    let setOekaTablet (x: int) (y: int) (touch: bool) (click: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.OekaTablet <- OekaTablet.setInput x y touch click machine.Bus.OekaTablet
        machine

    let setZapper (x: int) (y: int) (trigger: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Zapper <- Zapper.setInput x y trigger machine.Bus.Zapper
        machine

    let setZapperAttached (on: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Zapper <-
            { machine.Bus.Zapper with
                Attached = on }

        machine

    let setPaddle (x: int) (button: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Paddle <- Paddle.setInput x button machine.Bus.Paddle
        machine

    let setPaddleAttached (kind: PaddleKind option) (machine: NesMachine) : NesMachine =
        machine.Bus.Paddle <-
            { machine.Bus.Paddle with
                Attached = kind }

        machine

    let microphone (machine: NesMachine) : MicrophoneState = machine.Bus.Microphone

    let setMicrophone (held: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Microphone <-
            { machine.Bus.Microphone with
                Held = held }

        machine

    let setMicrophoneAttached (on: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.Microphone <-
            { machine.Bus.Microphone with
                Attached = on }

        machine

    let setFamilyKeys (pressed: int seq) (machine: NesMachine) : NesMachine =
        machine.Bus.FamilyKeyboard <- FamilyKeyboard.setKeys pressed machine.Bus.FamilyKeyboard
        machine

    let setFamilyKeyboardAttached (on: bool) (machine: NesMachine) : NesMachine =
        machine.Bus.FamilyKeyboard <-
            { machine.Bus.FamilyKeyboard with
                Attached = on }

        machine

    let familyKeyboardAttached (machine: NesMachine) : bool = machine.Bus.FamilyKeyboard.Attached

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private acceptLines (cpu: CpuState) (bus: BusState) (opcode: byte) (cycles: int) : unit =
        if opcode = 0uy then
            Cpu.releaseIrq cpu |> ignore
        else
            let nmi = Bus.consumeNmiPending bus
            let irq = Bus.irqPolled bus
            let early = opcode &&& 0x1Fuy = 0x10uy && cycles = 3
            let lateNmi = early && nmi && bus.Sync.FreshNmi
            let lateIrq = early && irq && bus.Sync.FreshIrq

            if lateNmi || lateIrq then
                cpu.IrqDelay <- 1

            if nmi && not lateNmi then
                Cpu.requestNmi cpu |> ignore

            cpu.IrqPending <- irq

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private pollInterrupts (ctx: CpuStepContext) (bus: BusState) (cycles: int) : unit =
        let cpu = ctx.Cpu

        if Bus.consumeNmiPending bus then
            acceptLines cpu bus ctx.LastOpcode cycles
        elif not (Bus.irqPolled bus) then
            cpu.IrqPending <- false
        elif not cpu.IrqPending then
            acceptLines cpu bus ctx.LastOpcode cycles

#if FABLE_COMPILER
    let stepInPlace (machine: NesMachine) : CpuError voption =
#else
    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private stepCore (machine: NesMachine) : CpuError voption =
#endif
        let cyclesBefore = machine.Cpu.Cycles
        let bus' = Bus.beginCpuStep machine.Bus machine.Cpu.PC machine.Cpu.NmiPending

        let ctx = machine.Ctx
#if FABLE_COMPILER
        ctx.Cpu <- machine.Cpu
        ctx.Bus <- bus'
        bus'.HaltedCpu <- machine.Cpu
#else
        if not (obj.ReferenceEquals(ctx.Cpu, machine.Cpu)) then
            ctx.Cpu <- machine.Cpu
            bus'.HaltedCpu <- machine.Cpu

        if not (obj.ReferenceEquals(ctx.Bus, bus')) then
            ctx.Bus <- bus'
            bus'.HaltedCpu <- machine.Cpu
#endif

        match Cpu.stepContext ctx with
        | ValueNone ->
            let cpuCycles = int (ctx.Cpu.Cycles - cyclesBefore)
            let bus'' = Bus.endCpuStep ctx.Bus cpuCycles
            pollInterrupts ctx bus'' cpuCycles
            let cpu'' = ctx.Cpu

#if FABLE_COMPILER
            machine.Cpu <- cpu''
            machine.Bus <- bus''
#else
            if not (obj.ReferenceEquals(machine.Cpu, cpu'')) then
                machine.Cpu <- cpu''

            if not (obj.ReferenceEquals(machine.Bus, bus'')) then
                machine.Bus <- bus''
#endif

            let sync = bus''.Sync

            if sync.NmiDepth > 0 && ctx.LastOpcode = 0x40uy then
                sync.NmiDepth <- sync.NmiDepth - 1

                if sync.NmiDepth = 0 then
                    System.Array.Copy(bus''.Ram, machine.Settled, machine.Settled.Length)
                    machine.HasSettled <- true

            ValueNone
        | ValueSome e -> ValueSome e

#if !FABLE_COMPILER
    let stepInPlace (machine: NesMachine) : CpuError voption = stepCore machine

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private failStep (steps: int) (error: CpuError) : unit =
        failwithf "NesEmulator.RunFrame: step error at step %d: %A" steps error

    [<Literal>]
    let private QuietWaitMax = 32

    let inline private stepUntilQuietWith
        ([<InlineIfLambda>] looksIdle: uint16 -> bool)
        (machine: NesMachine)
        (target: uint64)
        (from: int)
        (quietFrom: int)
        (limit: int)
        : int =
        let mutable steps = from
        let mutable going = true
        let mutable idle = false

        while going && steps < limit && frameCount machine < target do
            let pc = machine.Cpu.PC

            match stepCore machine with
            | ValueNone -> ()
            | ValueSome e -> failStep steps e

            steps <- steps + 1
            Bus.replan machine.Bus

            idle <- steps < limit && looksIdle pc

            going <-
                not idle
                && (steps < quietFrom || machine.Bus.LagLimit - machine.Bus.Lag < QuietCpu.MaxCycles)

        if idle then ~~~steps else steps

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private stepUntilQuiet (machine: NesMachine) (target: uint64) (from: int) (quietFrom: int) (limit: int) : int =
        stepUntilQuietWith
            (fun pc -> Bus.looksIdle machine.Bus machine.Ctx.LastOpcode pc machine.Cpu.PC)
            machine
            target
            from
            quietFrom
            limit

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private stepUntilQuietUnwatched
        (machine: NesMachine)
        (target: uint64)
        (from: int)
        (quietFrom: int)
        (limit: int)
        : int =
        stepUntilQuietWith (fun _ -> false) machine target from quietFrom limit

    let private nextWait (wait: int) (ran: int) : int =
        if ran > 0 then 0 else min QuietWaitMax (wait * 2 + 1)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private storeRegister (machine: NesMachine) : bool =
        if QuietCpu.storeRegister machine.Ctx machine.Bus then
            pollInterrupts machine.Ctx machine.Bus 4
            Bus.replan machine.Bus
            true
        else
            false

    let internal runStepsUnwatched (machine: NesMachine) (target: uint64) (from: int) (limit: int) : int =
        let mutable steps = from
        let mutable wait = 0
        let mutable quiet = false

        while steps < limit && frameCount machine < target do
            if quiet then
                quiet <- false
            else
                steps <- stepUntilQuietUnwatched machine target steps (steps + wait) limit

            if steps < limit && frameCount machine < target then
                let before = steps
                steps <- QuietCpu.run machine.Ctx machine.Bus steps limit
                wait <- nextWait wait (steps - before)

                let spun =
                    if steps > before && QuietCpu.isZpWait machine.Ctx.LastOpcode then
                        QuietCpu.spinWait machine.Ctx machine.Bus (limit - steps)
                    else
                        0

                if spun > 0 then
                    steps <- steps + spun
                elif steps < limit && storeRegister machine then
                    steps <- steps + 1
                    wait <- 0
                    quiet <- machine.Bus.LagLimit - machine.Bus.Lag >= QuietCpu.MaxCycles

        steps

    let internal runSteps (machine: NesMachine) (target: uint64) (from: int) (limit: int) : int =
        let mutable steps = from
        let mutable wait = 0
        let mutable idle = false
        let mutable quiet = machine.Bus.LagLimit - machine.Bus.Lag >= QuietCpu.MaxCycles

        while not idle && steps < limit && frameCount machine < target do
            if quiet then
                quiet <- false
            else
                steps <- stepUntilQuiet machine target steps (steps + wait) limit

            if steps < 0 then
                idle <- true
                steps <- ~~~steps
            elif steps < limit && frameCount machine < target then
                let before = steps
                steps <- QuietCpu.run machine.Ctx machine.Bus steps limit

                idle <-
                    steps > before
                    && steps < limit
                    && Bus.looksIdle machine.Bus machine.Ctx.LastOpcode 0us machine.Cpu.PC

                wait <- nextWait wait (steps - before)

                if not idle && steps < limit && storeRegister machine then
                    steps <- steps + 1
                    wait <- 0
                    quiet <- machine.Bus.LagLimit - machine.Bus.Lag >= QuietCpu.MaxCycles

        steps

    let skipIdleLoop (machine: NesMachine) : bool =
        let cpu = machine.Cpu

        if
            not cpu.NmiPending
            && (not cpu.IrqPending || StatusFlags.isSet cpu.P StatusFlags.I)
            && cpu.IrqDelay = 0
            && not cpu.IrqBypassMask
            && OpcodeTable.isBuiltIn 0x4C
            && OpcodeTable.isBuiltIn 0xA5
            && OpcodeTable.isBuiltIn 0xF0
            && OpcodeTable.isBuiltIn 0xD0
        then
            let period =
                Bus.idleLoopPeriod machine.Bus machine.Ctx.LastOpcode cpu.PC cpu.A cpu.P

            if period > 0 then
                let n = Bus.idleRoom machine.Bus / period

                if n > 0 then
                    Bus.skipIdleCycles machine.Bus (n * period)
                    cpu.Cycles <- cpu.Cycles + float (n * period)

                true
            else
                false
        else
            false

    [<Literal>]
    let private IdleCheckEvery = 251

    [<Literal>]
    let private WatchWaitAfterSkip = 8

    [<Literal>]
    let private WatchSteps = 64

    [<Literal>]
    let private WatchWaitMax = 4096

    let private quietCpu (cpu: CpuState) : bool =
        not cpu.NmiPending
        && (not cpu.IrqPending || StatusFlags.isSet cpu.P StatusFlags.I)
        && cpu.IrqDelay = 0
        && not cpu.IrqBypassMask

    let private skipStatusPollAt (machine: NesMachine) (back: uint16) : bool =
        let cpu = machine.Cpu

        if not (quietCpu cpu) || machine.Bus.Tap.Active || not (OpcodeTable.allBuiltIn ()) then
            false
        else
            let shape = Bus.statusPollShape machine.Bus (cpu.PC - back)
            let period = shape &&& 0xFF

            if period = 0 then
                false
            else
                let room = Bus.idleRoom machine.Bus
                let n = min room (Bus.statusPollRoom machine.Bus shape) / period

                if back <> 0us then
                    n >= 2
                else
                    if n > 0 then
                        Bus.skipIdleCycles machine.Bus (n * period)
                        cpu.Cycles <- cpu.Cycles + float (n * period)

                    n > 0

    [<Literal>]
    let private CountedCheckEvery = 16

    let private skipCountedPollAt (machine: NesMachine) (back: uint16) : int =
        let cpu = machine.Cpu
        let shape = Bus.countedPollShape machine.Bus (cpu.PC - back)

        if
            shape = 0
            || not (quietCpu cpu)
            || machine.Bus.Tap.Active
            || not (OpcodeTable.allBuiltIn ())
        then
            0
        else
            let period = shape &&& 0xFF
            let count = byte (shape >>> 24)
            let inCell = count = 0xCEuy
            let onX = count = 0xCAuy || count = 0xE8uy
            let down = inCell || count = 0xCAuy || count = 0x88uy

            let value =
                if inCell then
                    machine.Bus.Ram.[Bus.countedCell machine.Bus (cpu.PC - back)]
                elif onX then
                    cpu.X
                else
                    cpu.Y

            let left = int ((if down then value else 0uy - value) - 1uy)
            let room = Bus.idleRoom machine.Bus
            let n = min left ((min room (Bus.statusPollRoom machine.Bus shape)) / period)

            if back <> 0us then
                if n >= 2 then 1 else CountedCheckEvery
            elif n > 0 then
                let next = if down then value - byte n else value + byte n
                cpu.A <- machine.Bus.PpuLive.Status &&& byte (shape >>> 8)

                if inCell then
                    machine.Bus.Ram.[Bus.countedCell machine.Bus cpu.PC] <- next
                    machine.Bus.IdleTaint <- machine.Bus.IdleTaint + 1
                elif onX then
                    cpu.X <- next
                else
                    cpu.Y <- next

                Bus.skipIdleCycles machine.Bus (n * period)
                cpu.Cycles <- cpu.Cycles + float (n * period)
                1
            else
                CountedCheckEvery

    let private skipCountedPoll (machine: NesMachine) (op: byte) : int =
        let back = Bus.countedPollBack machine.Bus op machine.Cpu.PC

        if back < 0 then
            0
        else
            skipCountedPollAt machine (uint16 back)

    let private skipStatusPoll (machine: NesMachine) (watch: IdleWatch) : int =
        let op = machine.Ctx.LastOpcode
        let taint = machine.Bus.IdleTaint

        if taint = watch.PollTaint then
            0
        else
            let near =
                ((op = 0xADuy || op = 0x2Cuy) && skipStatusPollAt machine 3us)
                || (op = 0x29uy && skipStatusPollAt machine 5us)

            if near then
                1
            else
                let counted = skipCountedPoll machine op

                if counted > 0 then
                    counted
                else
                    watch.PollTaint <- taint

                    if (op &&& 0x1Fuy) = 0x10uy && skipStatusPollAt machine 0us then
                        1
                    else
                        0

    let private watchable (op: byte) : bool =
        op <> 0x00uy
        && op <> 0x28uy
        && op <> 0x40uy
        && op <> 0x58uy
        && op <> 0x78uy
        && OpcodeTable.isBuiltIn (int op)

    let private startWatch (machine: NesMachine) (watch: IdleWatch) : unit =
        let cpu = machine.Cpu
        watch.Pc <- int cpu.PC
        watch.A <- cpu.A
        watch.X <- cpu.X
        watch.Y <- cpu.Y
        watch.P <- cpu.P
        watch.SP <- cpu.SP
        watch.IrqPending <- cpu.IrqPending
        watch.Cycles <- cpu.Cycles
        watch.Taint <- machine.Bus.IdleTaint
        watch.Steps <- 0

    let private dropWatch (machine: NesMachine) (watch: IdleWatch) : bool =
        watch.Pc <- -1
        watch.Wait <- min WatchWaitMax (watch.Wait * 2)
        watch.NextStart <- machine.Cpu.Cycles + float watch.Wait
        false

    let private sameAsWatch (cpu: CpuState) (watch: IdleWatch) : bool =
        int cpu.PC = watch.Pc
        && cpu.A = watch.A
        && cpu.X = watch.X
        && cpu.Y = watch.Y
        && cpu.P = watch.P
        && cpu.SP = watch.SP
        && cpu.IrqPending = watch.IrqPending

    let private turnsLeft (cpu: CpuState) (watch: IdleWatch) : int =
        if cpu.X = watch.X - 1uy then int cpu.X
        elif cpu.Y = watch.Y - 1uy then int cpu.Y
        else 0

    let resetWatch (machine: NesMachine) (watch: IdleWatch) : unit =
        watch.Pc <- -1
        watch.NextStart <- min watch.NextStart (machine.Cpu.Cycles + float watch.Wait)

    let watchIdle (machine: NesMachine) (watch: IdleWatch) : bool =
        let cpu = machine.Cpu
        let op = machine.Ctx.LastOpcode

        if watch.Pc < 0 then
            if
                cpu.Cycles >= watch.NextStart
                && (op = 0x4Cuy || (op &&& 0x1Fuy) = 0x10uy)
                && watchable op
                && quietCpu cpu
                && not machine.Bus.Tap.Active
            then
                startWatch machine watch
                true
            else
                false
        elif
            not (quietCpu cpu)
            || not (watchable op)
            || machine.Bus.Tap.Active
            || machine.Bus.IdleTaint <> watch.Taint
        then
            dropWatch machine watch
        else
            watch.Steps <- watch.Steps + 1

            if watch.Steps > WatchSteps then
                dropWatch machine watch
            elif sameAsWatch cpu watch then
                let period = int (cpu.Cycles - watch.Cycles)

                if period > 0 then
                    let n = Bus.idleRoom machine.Bus / period

                    if n > 0 then
                        Bus.skipIdleCycles machine.Bus (n * period)
                        cpu.Cycles <- cpu.Cycles + float (n * period)
                        watch.Skips <- watch.Skips + 1
                        watch.Wait <- WatchWaitAfterSkip

                startWatch machine watch
                true
            elif
                op = 0xD0uy
                && int cpu.PC = watch.Pc
                && turnsLeft cpu watch * watch.Steps > WatchSteps
            then
                dropWatch machine watch
            else
                true

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let idleCheckWatching (machine: NesMachine) (watch: IdleWatch) (target: uint64) (steps: int) : int =
        if frameCount machine >= target then
            steps + IdleCheckEvery
        else
            let polled = skipStatusPoll machine watch

            if polled > 0 then
                steps + polled
            elif watch.Pc >= 0 then
                if watchIdle machine watch then
                    steps + 1
                else
                    steps + IdleCheckEvery
            elif skipIdleLoop machine || machine.Ctx.LastOpcode = 0xA5uy then
                steps + 1
            else
                let near = QuietCpu.skipLoop machine.Ctx machine.Bus watch.LoopNotes

                if near > 0 then steps + near
                elif watchIdle machine watch then steps + 1
                else steps + IdleCheckEvery

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let idleCheck (machine: NesMachine) (target: uint64) (steps: int) : int =
        if
            frameCount machine < target
            && (skipIdleLoop machine || machine.Ctx.LastOpcode = 0xA5uy)
        then
            steps + 1
        else
            steps + IdleCheckEvery

#endif

    let step machine =
        match stepInPlace machine with
        | ValueNone -> Ok machine
        | ValueSome e -> Error e

    let private createMachine (declaredChrRam: int option) (cart: Cartridge) (mapper: MapperState) =
        let ppu = PpuState.create ()

        let chrRamSize =
            match cart.Header.Mapper with
            | 28 -> defaultArg declaredChrRam Mapper28.ChrRamSize
            | 13 -> 16384
            | 96 -> Mapper96.ChrRamSize
            | _ -> defaultArg declaredChrRam 8192

        let cartRamSize =
            match mapper with
            | IremLrog017 _ -> Mapper77.CartRamSize
            | _ -> 0

        let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror, chrRamSize, cartRamSize)
        let bus = Bus.create cart mapper ppu ppuBus
        let ctx' = Interrupt.reset (CpuStepContext.create (CpuState.create ()) bus)

        { Cpu = ctx'.Cpu
          Bus = ctx'.Bus
          Ctx = ctx'
          Settled = Array.zeroCreate bus.Ram.Length
          HasSettled = false }

    let fromCartridge (cart: Cartridge) (mapper: MapperState) = createMachine None cart mapper

    let loadRomBytes (data: byte[]) =
        match INes.parse data with
        | Error e -> Error e
        | Ok cart when cart.ChrRom.Length = 0 && Mapper.needsChrRom cart.Header.Mapper ->
            Error(INes.ChrRomRequired cart.Header.Mapper)
        | Ok cart ->
            match Mapper.create cart with
            | Some mapper ->
                let machine = createMachine (INes.chrRamSize data) cart mapper

                match INes.defaultExpansion data with
                | Some 8
                | Some 9 -> Ok(setZapperAttached true machine)
                | Some 0x0F -> Ok(setPaddleAttached (Some NesPort2) machine)
                | Some 0x10 -> Ok(setPaddleAttached (Some FamicomExpansion) machine)
                | Some 0x23 -> Ok(setFamilyKeyboardAttached true machine)
                | _ -> Ok machine
            | None -> Error(INes.UnsupportedMapper cart.Header.Mapper)

#if !FABLE_COMPILER
    let loadRom (path: string) =
        loadRomBytes (System.IO.File.ReadAllBytes path)
#endif

    let softReset (machine: NesMachine) : NesMachine =
        machine.Bus.Ppu <- PpuState.softReset machine.Bus.Ppu
        machine.Bus.Apu <- Apu.softReset machine.Bus.Apu
        let ctx' = Interrupt.softReset (CpuStepContext.create machine.Cpu machine.Bus)
        machine.Cpu <- ctx'.Cpu
        machine.Bus <- ctx'.Bus
        machine.Bus.Sync.NmiDepth <- 0
        machine.HasSettled <- false
        machine
