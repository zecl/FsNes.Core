namespace FsNes.Core.Cpu

open FsNes.Core.Bus

module Addressing =
    let private readWord (ctx: CpuStepContext) (addr: uint16) =
        let lo = Bus.readValue ctx.Bus addr
        let hi = Bus.readValue ctx.Bus (addr + 1us)
        uint16 lo ||| (uint16 hi <<< 8)

    let private readWordWithBug (ctx: CpuStepContext) (addr: uint16) =
        let lo = Bus.readValue ctx.Bus addr
        let hiAddr = (addr &&& 0xFF00us) ||| uint16 ((byte addr + 1uy) &&& 0xFFuy)
        let hi = Bus.readValue ctx.Bus hiAddr
        uint16 lo ||| (uint16 hi <<< 8)

    let private pageCrossed (a: uint16) (b: uint16) =
        if (a &&& 0xFF00us) <> (b &&& 0xFF00us) then 1 else 0

    let private ok (ctx: CpuStepContext) addr extra : AddressResolution =
        let r = ctx.Resolution
        r.Address <- addr
        r.ExtraCycles <- extra
        r

    let resolve (ctx: CpuStepContext) (operandPc: uint16) (mode: AddressingMode) : AddressResolution =
        match mode with
        | Implied
        | Accumulator -> ok ctx 0us 0
        | Immediate -> ok ctx operandPc 0
        | ZeroPage ->
            let b = Bus.readValue ctx.Bus operandPc
            ok ctx (uint16 b) 0
        | ZeroPageX ->
            let b = Bus.readValue ctx.Bus operandPc

            if not (Bus.tryPass ctx.Bus 1) then
                Bus.passCycle ctx.Bus (uint16 b)

            ok ctx (uint16 ((b + ctx.Cpu.X) &&& 0xFFuy)) 0
        | ZeroPageY ->
            let b = Bus.readValue ctx.Bus operandPc

            if not (Bus.tryPass ctx.Bus 1) then
                Bus.passCycle ctx.Bus (uint16 b)

            ok ctx (uint16 ((b + ctx.Cpu.Y) &&& 0xFFuy)) 0
        | Absolute -> ok ctx (readWord ctx operandPc) 0
        | AbsoluteX ->
            let base' = readWord ctx operandPc
            let addr = (base' + uint16 ctx.Cpu.X) &&& 0xFFFFus
            ok ctx addr (pageCrossed base' addr)
        | AbsoluteY ->
            let base' = readWord ctx operandPc
            let addr = (base' + uint16 ctx.Cpu.Y) &&& 0xFFFFus
            ok ctx addr (pageCrossed base' addr)
        | Indirect ->
            let ptr = readWord ctx operandPc
            ok ctx (readWordWithBug ctx ptr) 0
        | IndirectX ->
            let b = Bus.readValue ctx.Bus operandPc
            Bus.readValue ctx.Bus (uint16 b) |> ignore
            let zp = (b + ctx.Cpu.X) &&& 0xFFuy
            let lo = Bus.readValue ctx.Bus (uint16 zp)
            let hi = Bus.readValue ctx.Bus (uint16 ((zp + 1uy) &&& 0xFFuy))
            ok ctx (uint16 lo ||| (uint16 hi <<< 8)) 0
        | IndirectY ->
            let zp = Bus.readValue ctx.Bus operandPc
            let lo = Bus.readValue ctx.Bus (uint16 zp)
            let hi = Bus.readValue ctx.Bus (uint16 ((zp + 1uy) &&& 0xFFuy))
            let base' = uint16 lo ||| (uint16 hi <<< 8)
            let addr = (base' + uint16 ctx.Cpu.Y) &&& 0xFFFFus
            ok ctx addr (pageCrossed base' addr)
        | Relative ->
            let offset = Bus.readValue ctx.Bus operandPc
            ok ctx (uint16 (int operandPc + 1 + int (int8 offset))) 0
