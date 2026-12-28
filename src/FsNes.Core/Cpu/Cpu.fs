namespace FsNes.Core.Cpu

open FsNes.Core

open FsNes.Core.Bus

module Cpu =

    let private opcodeCli = 0x58uy
    let private opcodeSei = 0x78uy
    let private opcodePlp = 0x28uy
    let private opcodeJsr = 0x20uy

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tryServiceInterrupts (ctx: CpuStepContext) : Result<CpuStepContext, CpuError> option =
        let cpu = ctx.Cpu

        if cpu.NmiPending then
            cpu.NmiPending <- false
            Interrupt.nmi ctx |> Some
        elif
            cpu.IrqPending
            && cpu.IrqDelay = 0
            && (cpu.IrqBypassMask || not (StatusFlags.isSet cpu.P StatusFlags.I))
        then
            cpu.IrqPending <- false
            Interrupt.irq ctx |> Some
        else
            None

    let private clearPolledMask (cpu: CpuState) : unit =
        cpu.IrqDelay <- 0
        cpu.IrqBypassMask <- false

    let private keepPolledMask (pBefore: byte) (cpu: CpuState) (opcode: byte) : unit =
        if opcode = opcodeCli || opcode = opcodeSei || opcode = opcodePlp then
            let before = StatusFlags.isSet pBefore StatusFlags.I

            if before <> StatusFlags.isSet cpu.P StatusFlags.I then
                if before then
                    cpu.IrqDelay <- 1
                else
                    cpu.IrqBypassMask <- true

    let dummyReadAddr (r: AddressResolution) : uint16 =
        if r.ExtraCycles > 0 then
            (((r.Address &&& 0xFF00us) - 0x0100us) &&& 0xFF00us)
            ||| (r.Address &&& 0x00FFus)
        else
            r.Address

    let private applyDummyRead (ctx: CpuStepContext) (policy: DummyReadPolicy) (r: AddressResolution) : CpuStepContext =
        match policy with
        | NoDummyRead -> ctx
        | ReadCross when r.ExtraCycles = 0 -> ctx
        | ReadCross
        | AlwaysIndexed ->
            Bus.readValue ctx.Bus (dummyReadAddr r) |> ignore
            ctx

#if !FABLE_COMPILER
    [<AllowNullLiteral>]
    type private AdaptedExecute
        (entry: InstructionEntry, run: OptimizedClosures.FSharpFunc<CpuStepContext, AddressResolution, CpuError voption>)
        =
        member _.Entry = entry
        member _.Run = run

    let private adapted: AdaptedExecute[] = Array.zeroCreate 256

    let private executorOf (opcode: int) (entry: InstructionEntry) =
        let c = FastArray.itemUnchecked opcode adapted

        if not (isNull c) && obj.ReferenceEquals(c.Entry, entry) then
            c.Run
        else
            let run = OptimizedClosures.FSharpFunc<_, _, _>.Adapt entry.Execute

            adapted.[opcode] <- AdaptedExecute(entry, run)
            run

    let inline private withNZ (p: byte) (v: byte) =
        (p &&& 0x7Duy) ||| (v &&& 0x80uy) ||| (if v = 0uy then 0x02uy else 0uy)

    let private fastBranch (ctx: CpuStepContext) (flag: byte) (whenSet: bool) =
        let cpu = ctx.Cpu
        let operandPc = cpu.PC + 1us
        let offset = Bus.readValue ctx.Bus operandPc
        let target = uint16 (int operandPc + 1 + int (int8 offset))
        let r = ctx.Resolution
        r.Address <- target
        r.ExtraCycles <- 0
        let nextPc = operandPc + 1us
        cpu.PC <- nextPc
        cpu.Cycles <- cpu.Cycles + 2.0

        if (cpu.P &&& flag <> 0uy) = whenSet then
            cpu.PC <- target

            cpu.Cycles <-
                cpu.Cycles
                + (if (target &&& 0xFF00us) <> (nextPc &&& 0xFF00us) then
                       2.0
                   else
                       1.0)

    let private fastImpliedFor (ctx: CpuStepContext) (cycles: float) =
        let r = ctx.Resolution
        r.Address <- 0us
        r.ExtraCycles <- 0
        let cpu = ctx.Cpu
        cpu.PC <- cpu.PC + 1us
        cpu.Cycles <- cpu.Cycles + cycles
        cpu

    let private fastImplied (ctx: CpuStepContext) = fastImpliedFor ctx 2.0

    let private fastOperand (ctx: CpuStepContext) (addr: uint16) (size: uint16) (cycles: float) =
        let r = ctx.Resolution
        r.Address <- addr
        r.ExtraCycles <- 0
        let cpu = ctx.Cpu
        cpu.PC <- cpu.PC + 1us + size
        cpu.Cycles <- cpu.Cycles + cycles

    let private fastAbsolute (ctx: CpuStepContext) (cycles: float) =
        let pc = ctx.Cpu.PC
        let lo = Bus.readValue ctx.Bus (pc + 1us)
        let hi = Bus.readValue ctx.Bus (pc + 2us)
        let addr = uint16 lo ||| (uint16 hi <<< 8)
        fastOperand ctx addr 2us cycles
        addr

    let private fastIndexedFrom
        (ctx: CpuStepContext)
        (baseAddr: uint16)
        (size: uint16)
        (index: byte)
        (cycles: float)
        (penalty: bool)
        (readCross: bool)
        =
        let addr = baseAddr + uint16 index
        let crossed = (baseAddr &&& 0xFF00us) <> (addr &&& 0xFF00us)
        let extra = if crossed then 1 else 0
        let r = ctx.Resolution
        r.Address <- addr
        r.ExtraCycles <- extra
        let cpu = ctx.Cpu
        cpu.PC <- cpu.PC + 1us + size
        cpu.Cycles <- cpu.Cycles + cycles + (if penalty then float extra else 0.0)

        if crossed then
            Bus.readValue ctx.Bus ((((addr &&& 0xFF00us) - 0x0100us) &&& 0xFF00us) ||| (addr &&& 0x00FFus))
            |> ignore
        elif not readCross then
            Bus.readValue ctx.Bus addr |> ignore

        addr

    let private fastAbsoluteIndexed
        (ctx: CpuStepContext)
        (useY: bool)
        (cycles: float)
        (penalty: bool)
        (readCross: bool)
        =
        let pc = ctx.Cpu.PC
        let lo = Bus.readValue ctx.Bus (pc + 1us)
        let hi = Bus.readValue ctx.Bus (pc + 2us)
        let index = if useY then ctx.Cpu.Y else ctx.Cpu.X
        fastIndexedFrom ctx (uint16 lo ||| (uint16 hi <<< 8)) 2us index cycles penalty readCross

    let private fastIndirectY (ctx: CpuStepContext) =
        let zp = Bus.readValue ctx.Bus (ctx.Cpu.PC + 1us)
        let lo = Bus.readValue ctx.Bus (uint16 zp)
        let hi = Bus.readValue ctx.Bus (uint16 (zp + 1uy))
        fastIndexedFrom ctx (uint16 lo ||| (uint16 hi <<< 8)) 1us ctx.Cpu.Y 5.0 true true

    let private fastPush (ctx: CpuStepContext) (value: byte) =
        let cpu = ctx.Cpu
        Bus.write ctx.Bus (0x0100us + uint16 cpu.SP) value |> ignore
        cpu.SP <- cpu.SP - 1uy

    let private fastPop (ctx: CpuStepContext) =
        let cpu = ctx.Cpu
        cpu.SP <- cpu.SP + 1uy
        Bus.readValue ctx.Bus (0x0100us + uint16 cpu.SP)

    let private fastLoadA (ctx: CpuStepContext) (addr: uint16) =
        let v = Bus.readValue ctx.Bus addr
        let cpu = ctx.Cpu
        cpu.A <- v
        cpu.P <- withNZ cpu.P v

    let private fastExecuteMore (ctx: CpuStepContext) (op: int) =
        let cpu = ctx.Cpu

        match op with
        | 0xAD -> fastLoadA ctx (fastAbsolute ctx 4.0)
        | 0x8D ->
            let addr = fastAbsolute ctx 4.0
            Bus.write ctx.Bus addr cpu.A |> ignore
        | 0x2C ->
            let addr = fastAbsolute ctx 4.0
            let m = Bus.readValue ctx.Bus addr

            cpu.P <-
                (cpu.P &&& 0x3Duy)
                ||| (m &&& 0xC0uy)
                ||| (if cpu.A &&& m = 0uy then 0x02uy else 0uy)
        | 0xBD -> fastLoadA ctx (fastAbsoluteIndexed ctx false 4.0 true true)
        | 0xB9 -> fastLoadA ctx (fastAbsoluteIndexed ctx true 4.0 true true)
        | 0x9D ->
            let addr = fastAbsoluteIndexed ctx false 5.0 false false
            Bus.write ctx.Bus addr cpu.A |> ignore
        | 0x99 ->
            let addr = fastAbsoluteIndexed ctx true 5.0 false false
            Bus.write ctx.Bus addr cpu.A |> ignore
        | 0xB1 -> fastLoadA ctx (fastIndirectY ctx)
        | 0x29 ->
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let m = Bus.readValue ctx.Bus addr
            let v = cpu.A &&& m
            cpu.A <- v
            cpu.P <- withNZ cpu.P v
        | 0x69 ->
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let m = Bus.readValue ctx.Bus addr
            let a = cpu.A
            let result = uint16 a + uint16 m + uint16 (cpu.P &&& 0x01uy)
            let result8 = byte result
            let v = (a ^^^ result8) &&& (m ^^^ result8) &&& 0x80uy
            cpu.A <- result8

            cpu.P <- withNZ ((cpu.P &&& 0xBEuy) ||| (if result > 0xFFus then 0x01uy else 0uy) ||| (v >>> 1)) result8
        | 0x4A ->
            let c = fastImplied ctx
            let a = c.A
            let v = a >>> 1
            c.A <- v
            c.P <- withNZ ((c.P &&& 0xFEuy) ||| (a &&& 0x01uy)) v
        | 0x0A ->
            let c = fastImplied ctx
            let a = c.A
            let v = a <<< 1
            c.A <- v
            c.P <- withNZ ((c.P &&& 0xFEuy) ||| (a >>> 7)) v
        | 0x18 ->
            let c = fastImplied ctx
            c.P <- c.P &&& 0xFEuy
        | 0x38 ->
            let c = fastImplied ctx
            c.P <- c.P ||| 0x01uy
        | 0xA0 ->
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let v = Bus.readValue ctx.Bus addr
            cpu.Y <- v
            cpu.P <- withNZ cpu.P v
        | 0xA2 ->
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let v = Bus.readValue ctx.Bus addr
            cpu.X <- v
            cpu.P <- withNZ cpu.P v
        | 0xA6 ->
            let addr = uint16 (Bus.readValue ctx.Bus (cpu.PC + 1us))
            fastOperand ctx addr 1us 3.0
            let v = Bus.readValue ctx.Bus addr
            cpu.X <- v
            cpu.P <- withNZ cpu.P v
        | 0x86 ->
            let addr = uint16 (Bus.readValue ctx.Bus (cpu.PC + 1us))
            fastOperand ctx addr 1us 3.0
            Bus.write ctx.Bus addr cpu.X |> ignore
        | 0xAA ->
            let c = fastImplied ctx
            let v = c.A
            c.X <- v
            c.P <- withNZ c.P v
        | 0xA8 ->
            let c = fastImplied ctx
            let v = c.A
            c.Y <- v
            c.P <- withNZ c.P v
        | 0x8A ->
            let c = fastImplied ctx
            let v = c.X
            c.A <- v
            c.P <- withNZ c.P v
        | 0x98 ->
            let c = fastImplied ctx
            let v = c.Y
            c.A <- v
            c.P <- withNZ c.P v
        | 0x20 ->
            let last = cpu.PC + 2us
            let lo = Bus.readValue ctx.Bus (cpu.PC + 1us)

            if not (Bus.tryPass ctx.Bus 1) then
                Execute.passStack ctx

            fastPush ctx (byte (last >>> 8))
            fastPush ctx (byte last)
            let hi = Bus.readValue ctx.Bus last
            let target = uint16 lo ||| (uint16 hi <<< 8)
            fastOperand ctx target 2us 6.0
            cpu.PC <- target
        | 0x60 ->
            let c = fastImpliedFor ctx 6.0

            if not (Bus.tryPass ctx.Bus 2) then
                Bus.passCycle ctx.Bus c.PC
                Execute.passStack ctx

            let lo = fastPop ctx
            let hi = fastPop ctx
            let addr = uint16 lo ||| (uint16 hi <<< 8)
            Execute.returnFetch ctx addr
            c.PC <- addr + 1us
        | 0x48 ->
            let c = fastImpliedFor ctx 3.0

            if not (Bus.tryPass ctx.Bus 1) then
                Bus.passCycle ctx.Bus c.PC

            fastPush ctx cpu.A
        | 0x68 ->
            let c = fastImpliedFor ctx 4.0

            if not (Bus.tryPass ctx.Bus 2) then
                Bus.passCycle ctx.Bus c.PC
                Execute.passStack ctx

            let v = fastPop ctx
            c.A <- v
            c.P <- withNZ c.P v
        | _ -> ()

    let private fastExecute (ctx: CpuStepContext) (op: int) =
        let cpu = ctx.Cpu

        match op with
        | 0xF0 -> fastBranch ctx 0x02uy true
        | 0xD0 -> fastBranch ctx 0x02uy false
        | 0xB0 -> fastBranch ctx 0x01uy true
        | 0x90 -> fastBranch ctx 0x01uy false
        | 0x10 -> fastBranch ctx 0x80uy false
        | 0x30 -> fastBranch ctx 0x80uy true
        | 0x4C ->
            let pc = cpu.PC
            let lo = Bus.readValue ctx.Bus (pc + 1us)
            let hi = Bus.readValue ctx.Bus (pc + 2us)
            let target = uint16 lo ||| (uint16 hi <<< 8)
            fastOperand ctx target 2us 3.0
            cpu.PC <- target
        | 0xE8 ->
            let c = fastImplied ctx
            let v = c.X + 1uy
            c.X <- v
            c.P <- withNZ c.P v
        | 0xC8 ->
            let c = fastImplied ctx
            let v = c.Y + 1uy
            c.Y <- v
            c.P <- withNZ c.P v
        | 0x88 ->
            let c = fastImplied ctx
            let v = c.Y - 1uy
            c.Y <- v
            c.P <- withNZ c.P v
        | 0xCA ->
            let c = fastImplied ctx
            let v = c.X - 1uy
            c.X <- v
            c.P <- withNZ c.P v
        | 0xA5 ->
            let addr = uint16 (Bus.readValue ctx.Bus (cpu.PC + 1us))
            fastOperand ctx addr 1us 3.0
            let v = Bus.readValue ctx.Bus addr
            cpu.A <- v
            cpu.P <- withNZ cpu.P v
        | 0xB5 ->
            let b = Bus.readValue ctx.Bus (cpu.PC + 1us)

            if not (Bus.tryPass ctx.Bus 1) then
                Bus.passCycle ctx.Bus (uint16 b)

            let addr = uint16 (b + cpu.X)
            fastOperand ctx addr 1us 4.0
            let v = Bus.readValue ctx.Bus addr
            cpu.A <- v
            cpu.P <- withNZ cpu.P v
        | 0xA9 ->
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let v = Bus.readValue ctx.Bus addr
            cpu.A <- v
            cpu.P <- withNZ cpu.P v
        | 0x85 ->
            let addr = uint16 (Bus.readValue ctx.Bus (cpu.PC + 1us))
            fastOperand ctx addr 1us 3.0
            Bus.write ctx.Bus addr cpu.A |> ignore
        | 0xC9 ->
            let a = cpu.A
            let addr = cpu.PC + 1us
            fastOperand ctx addr 1us 2.0
            let m = Bus.readValue ctx.Bus addr
            let pc = (cpu.P &&& 0x7Cuy) ||| (if a >= m then 0x01uy else 0uy)
            cpu.P <- withNZ pc (a - m)
        | _ -> fastExecuteMore ctx op
#endif

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
#if FABLE_COMPILER
    let private executeInstruction (ctx: CpuStepContext) (opcode: byte) : CpuError voption =
#else
    let private executeTable (ctx: CpuStepContext) (opcode: byte) : CpuError voption =
#endif
        match FastArray.itemUnchecked (int opcode) OpcodeTable.table with
        | None -> ValueSome(InvalidOpcode opcode)
        | Some entry ->
            let cpu = ctx.Cpu
            let operandPc = cpu.PC + 1us
            let nextPc = operandPc + uint16 entry.OperandSize

            let resolution =
                if opcode = opcodeJsr then
                    ctx.Resolution.ExtraCycles <- 0
                    ctx.Resolution
                else
                    Addressing.resolve ctx operandPc entry.Mode

            let pageCycles =
                if entry.HasPagePenalty then
                    float resolution.ExtraCycles
                else
                    0.0

            cpu.PC <- nextPc
            cpu.Cycles <- cpu.Cycles + float entry.BaseCycles + pageCycles

            if entry.OperandSize = 0 && Bus.isIo operandPc then
                Bus.readValue ctx.Bus operandPc |> ignore

            let ctx2 = applyDummyRead ctx entry.DummyRead resolution
#if FABLE_COMPILER
            entry.Execute ctx2 resolution
#else
            (executorOf (int opcode) entry).Invoke(ctx2, resolution)
#endif

    let private toV r =
        match r with
        | Ok _ -> ValueNone
        | Error e -> ValueSome e

#if !FABLE_COMPILER
    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private interruptReady (cpu: CpuState) : bool =
        cpu.NmiPending
        || (cpu.IrqPending
            && cpu.IrqDelay = 0
            && (cpu.IrqBypassMask || not (StatusFlags.isSet cpu.P StatusFlags.I)))

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private serviceInterrupt (ctx: CpuStepContext) : CpuError voption =
        ctx.Bus.IdleTaint <- ctx.Bus.IdleTaint + 1

        match tryServiceInterrupts ctx with
        | Some r ->
            clearPolledMask ctx.Cpu
            toV r
        | None -> ValueNone

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private stepTable (ctx: CpuStepContext) (opcode: byte) (pBefore: byte) : CpuError voption =
        match executeTable ctx opcode with
        | ValueSome e -> ValueSome e
        | ValueNone ->
            keepPolledMask pBefore ctx.Cpu opcode
            ValueNone

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private stepTapped (ctx: CpuStepContext) : CpuError voption =
        let cpu = ctx.Cpu
        let pBefore = cpu.P
        let opcode = Bus.readValue ctx.Bus cpu.PC
        ctx.LastOpcode <- opcode
        stepTable ctx opcode pBefore

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private dispatch (ctx: CpuStepContext) (opcode: byte) : CpuError voption =
        ctx.LastOpcode <- opcode

        if OpcodeTable.isFast (int opcode) then
            fastExecute ctx (int opcode)
            ValueNone
        else
            stepTable ctx opcode ctx.Cpu.P

    let private nearIo (pc: uint16) : bool = pc - 0x1FFEus < 0x4002us

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private stepLow (ctx: CpuStepContext) : CpuError voption =
        let cpu = ctx.Cpu
        let pc = cpu.PC
        let opcode = Bus.readValue ctx.Bus pc

        if nearIo pc then
            ctx.LastOpcode <- opcode
            stepTable ctx opcode cpu.P
        else
            dispatch ctx opcode

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let stepContext (ctx: CpuStepContext) : CpuError voption =
        let cpu = ctx.Cpu

        if interruptReady cpu then
            ctx.LastOpcode <- 0uy
            serviceInterrupt ctx
        else
            if cpu.IrqDelay > 0 || cpu.IrqBypassMask then
                clearPolledMask cpu

            if ctx.Bus.Tap.Active then
                stepTapped ctx
            else
                let pc = cpu.PC

                if pc >= 0x8000us then
                    dispatch ctx (Bus.readValue ctx.Bus pc)
                else
                    stepLow ctx
#else
    let stepContext (ctx: CpuStepContext) : CpuError voption =
        match tryServiceInterrupts ctx with
        | Some r ->
            clearPolledMask ctx.Cpu
            ctx.LastOpcode <- 0uy
            toV r
        | None ->
            clearPolledMask ctx.Cpu
            let pBefore = ctx.Cpu.P
            let opcodeAtStart = Bus.readValue ctx.Bus ctx.Cpu.PC
            ctx.LastOpcode <- opcodeAtStart

            match executeInstruction ctx opcodeAtStart with
            | ValueSome e -> ValueSome e
            | ValueNone ->
                keepPolledMask pBefore ctx.Cpu opcodeAtStart
                ValueNone
#endif

    let reset (bus: BusState) : CpuState * BusState =
        let ctx' = Interrupt.reset (CpuStepContext.create (CpuState.create ()) bus)
        ctx'.Cpu, ctx'.Bus

    let requestNmi (state: CpuState) =
        state.NmiPending <- true
        state

    let requestIrq (state: CpuState) =
        state.IrqPending <- true
        state

    let releaseIrq (state: CpuState) =
        state.IrqPending <- false
        state
