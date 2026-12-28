namespace FsNes.Core.Cpu

open FsNes.Core.Bus

module Interrupt =

    [<Literal>]
    let VectorNmi = 0xFFFAus

    [<Literal>]
    let VectorReset = 0xFFFCus

    [<Literal>]
    let VectorIrq = 0xFFFEus

    [<Literal>]
    let NmiCycles = 7.0

    [<Literal>]
    let IrqCycles = 7.0

    [<Literal>]
    let ResetCycles = 7.0

    let private push8 (ctx: CpuStepContext) (value: byte) =
        let cpu = ctx.Cpu
        Bus.write ctx.Bus (0x0100us + uint16 cpu.SP) value |> ignore
        cpu.SP <- (cpu.SP - 1uy) &&& 0xFFuy
        ctx

    let private push16 (ctx: CpuStepContext) (value: uint16) =
        let ctx1 = push8 ctx (byte (value >>> 8))
        push8 ctx1 (byte value)

    let private readVector (ctx: CpuStepContext) (vector: uint16) : uint16 =
        let lo = Bus.readValue ctx.Bus vector
        let hi = Bus.readValue ctx.Bus (vector + 1us)
        uint16 lo ||| (uint16 hi <<< 8)

    let service
        (ctx: CpuStepContext)
        (vector: uint16)
        (breakFlag: bool)
        (extraCycles: float)
        : Result<CpuStepContext, CpuError> =
        if not breakFlag then
            Bus.readValue ctx.Bus ctx.Cpu.PC |> ignore
            Bus.readValue ctx.Bus ctx.Cpu.PC |> ignore

        let ctx1 = push16 ctx ctx.Cpu.PC
        let cpu = ctx1.Cpu

        let p =
            let cleared = cpu.P &&& ~~~StatusFlags.B

            if breakFlag then
                cleared ||| StatusFlags.B ||| StatusFlags.U
            else
                cleared ||| StatusFlags.U

        let ctx2 = push8 ctx1 p

        let vector =
            if vector = VectorIrq && Bus.takeNmiVector ctx2.Bus then
                VectorNmi
            else
                vector

        let pc = readVector ctx2 vector
        let cpu' = ctx2.Cpu
        cpu'.PC <- pc
        cpu'.P <- StatusFlags.set cpu'.P StatusFlags.I
        cpu'.Cycles <- cpu.Cycles + extraCycles
        Ok ctx2

    let reset (ctx: CpuStepContext) : CpuStepContext =
        let pc = readVector ctx VectorReset

        let bus' = Bus.endCpuStep ctx.Bus (int ResetCycles)

        let cpu' = CpuState.create ()
        cpu'.PC <- pc
        cpu'.Cycles <- ResetCycles
        CpuStepContext.create cpu' bus'

    let softReset (ctx: CpuStepContext) : CpuStepContext =
        let cpu = ctx.Cpu
        let sp0 = cpu.SP
        let pc = readVector ctx VectorReset

        let bus' = Bus.endCpuStep ctx.Bus (int ResetCycles)

        let cpu' = ctx.Cpu
        cpu'.SP <- sp0 - 3uy
        cpu'.PC <- pc
        cpu'.P <- StatusFlags.set cpu.P StatusFlags.I
        cpu'.Cycles <- cpu.Cycles + ResetCycles
        cpu'.NmiPending <- false
        cpu'.IrqPending <- false
        cpu'.IrqDelay <- 0
        cpu'.IrqBypassMask <- false
        { ctx with Bus = bus' }

    let nmi (ctx: CpuStepContext) = service ctx VectorNmi false NmiCycles

    let irq (ctx: CpuStepContext) = service ctx VectorIrq false IrqCycles
