namespace FsNes.Core.Cpu

open FsNes.Core.Bus

module Execute =


    let private rmwRead (bus: BusState) (addr: uint16) : byte =
        let m = Bus.readValue bus addr

        if addr &&& 0xFFFDus = 0x4014us then
            if addr = 0x4014us then
                Bus.writeBeforeOamDma bus m
            else
                Bus.writeBeforeStrobe bus m
        else
            Bus.write bus addr m |> ignore

            if addr >= 0x8000us then
                Bus.markRmwDummyWrite bus |> ignore

        m

    let private push8 (ctx: CpuStepContext) (value: byte) =
        let cpu = ctx.Cpu
        Bus.write ctx.Bus (0x0100us + uint16 cpu.SP) value |> ignore
        cpu.SP <- (cpu.SP - 1uy) &&& 0xFFuy
        ctx

    let private pop8 (ctx: CpuStepContext) =
        let cpu = ctx.Cpu
        cpu.SP <- (cpu.SP + 1uy) &&& 0xFFuy
        let value = Bus.readValue ctx.Bus (0x0100us + uint16 cpu.SP)
        (ctx, value)

    let private push16 (ctx: CpuStepContext) (value: uint16) =
        push8 (push8 ctx (byte (value >>> 8))) (byte value)

    let private pop16 (ctx: CpuStepContext) =
        let ctx1, lo = pop8 ctx
        let ctx2, hi = pop8 ctx1
        (ctx2, uint16 lo ||| (uint16 hi <<< 8))

    let private sf (flag: byte) (cond: bool) (p: byte) = StatusFlags.setIf p flag cond

    let private setNZ (state: CpuState) (value: byte) =
        state.P <-
            state.P
            |> sf StatusFlags.N ((value &&& 0x80uy) <> 0uy)
            |> sf StatusFlags.Z (value = 0uy)

        state

    let private ok (_ctx: CpuStepContext) : CpuError voption = ValueNone



    let lda (ctx: CpuStepContext) (r: AddressResolution) =
        let v = Bus.readValue ctx.Bus r.Address
        ctx.Cpu.A <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let ldx (ctx: CpuStepContext) (r: AddressResolution) =
        let v = Bus.readValue ctx.Bus r.Address
        ctx.Cpu.X <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let ldy (ctx: CpuStepContext) (r: AddressResolution) =
        let v = Bus.readValue ctx.Bus r.Address
        ctx.Cpu.Y <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let sta (ctx: CpuStepContext) (r: AddressResolution) =
        Bus.write ctx.Bus r.Address ctx.Cpu.A |> ignore
        ok ctx

    let stx (ctx: CpuStepContext) (r: AddressResolution) =
        Bus.write ctx.Bus r.Address ctx.Cpu.X |> ignore
        ok ctx

    let sty (ctx: CpuStepContext) (r: AddressResolution) =
        Bus.write ctx.Bus r.Address ctx.Cpu.Y |> ignore
        ok ctx


    let tax (ctx: CpuStepContext) _ =
        let a = ctx.Cpu.A
        ctx.Cpu.X <- a
        setNZ ctx.Cpu a |> ignore
        ok ctx

    let tay (ctx: CpuStepContext) _ =
        let a = ctx.Cpu.A
        ctx.Cpu.Y <- a
        setNZ ctx.Cpu a |> ignore
        ok ctx

    let txa (ctx: CpuStepContext) _ =
        let x = ctx.Cpu.X
        ctx.Cpu.A <- x
        setNZ ctx.Cpu x |> ignore
        ok ctx

    let tya (ctx: CpuStepContext) _ =
        let y = ctx.Cpu.Y
        ctx.Cpu.A <- y
        setNZ ctx.Cpu y |> ignore
        ok ctx

    let tsx (ctx: CpuStepContext) _ =
        let sp = ctx.Cpu.SP
        ctx.Cpu.X <- sp
        setNZ ctx.Cpu sp |> ignore
        ok ctx

    let txs (ctx: CpuStepContext) _ =
        ctx.Cpu.SP <- ctx.Cpu.X
        ok ctx


    let adc (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let a = uint16 cpu.A
        let c = if StatusFlags.isSet cpu.P StatusFlags.C then 1us else 0us
        let result = a + uint16 m + c
        let result8 = byte result
        let v = ((cpu.A ^^^ result8) &&& (m ^^^ result8) &&& 0x80uy) <> 0uy

        cpu.A <- result8

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (result > 0xFFus)
            |> sf StatusFlags.V v
            |> sf StatusFlags.N ((result8 &&& 0x80uy) <> 0uy)
            |> sf StatusFlags.Z (result8 = 0uy)

        ok ctx

    let sbc (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let mInv = ~~~m &&& 0xFFuy
        let a = uint16 cpu.A
        let c = if StatusFlags.isSet cpu.P StatusFlags.C then 1us else 0us
        let result = a + uint16 mInv + c
        let result8 = byte result
        let v = ((cpu.A ^^^ result8) &&& (mInv ^^^ result8) &&& 0x80uy) <> 0uy

        cpu.A <- result8

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (result > 0xFFus)
            |> sf StatusFlags.V v
            |> sf StatusFlags.N ((result8 &&& 0x80uy) <> 0uy)
            |> sf StatusFlags.Z (result8 = 0uy)

        ok ctx

    let inc (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let v = (m + 1uy) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore

        setNZ ctx.Cpu v |> ignore
        ok ctx

    let inx (ctx: CpuStepContext) _ =
        let v = (ctx.Cpu.X + 1uy) &&& 0xFFuy
        ctx.Cpu.X <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let iny (ctx: CpuStepContext) _ =
        let v = (ctx.Cpu.Y + 1uy) &&& 0xFFuy
        ctx.Cpu.Y <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let dec (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let v = (m - 1uy) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore

        setNZ ctx.Cpu v |> ignore
        ok ctx

    let dex (ctx: CpuStepContext) _ =
        let v = (ctx.Cpu.X - 1uy) &&& 0xFFuy
        ctx.Cpu.X <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let dey (ctx: CpuStepContext) _ =
        let v = (ctx.Cpu.Y - 1uy) &&& 0xFFuy
        ctx.Cpu.Y <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx


    let andOp (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let v = ctx.Cpu.A &&& m

        ctx.Cpu.A <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let ora (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let v = ctx.Cpu.A ||| m
        ctx.Cpu.A <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let eor (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let v = ctx.Cpu.A ^^^ m
        ctx.Cpu.A <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let bit (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu

        cpu.P <-
            cpu.P
            |> sf StatusFlags.Z ((cpu.A &&& m) = 0uy)
            |> sf StatusFlags.V ((m &&& 0x40uy) <> 0uy)
            |> sf StatusFlags.N ((m &&& 0x80uy) <> 0uy)

        ok ctx


    let aslA (ctx: CpuStepContext) _ =
        let cpu = ctx.Cpu
        let c = (cpu.A &&& 0x80uy) <> 0uy
        let v = (cpu.A <<< 1) &&& 0xFFuy
        cpu.P <- cpu.P |> sf StatusFlags.C c
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let aslM (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let c = (m &&& 0x80uy) <> 0uy
        let v = (m <<< 1) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore
        let cpu = ctx.Cpu
        cpu.P <- cpu.P |> sf StatusFlags.C c
        setNZ cpu v |> ignore
        ok ctx

    let lsrA (ctx: CpuStepContext) _ =
        let cpu = ctx.Cpu
        let c = (cpu.A &&& 0x01uy) <> 0uy
        let v = cpu.A >>> 1
        cpu.P <- cpu.P |> sf StatusFlags.C c
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let lsrM (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let c = (m &&& 0x01uy) <> 0uy
        let v = m >>> 1
        Bus.write ctx.Bus r.Address v |> ignore
        let cpu = ctx.Cpu
        cpu.P <- cpu.P |> sf StatusFlags.C c
        setNZ cpu v |> ignore
        ok ctx

    let rolA (ctx: CpuStepContext) _ =
        let cpu = ctx.Cpu
        let oldC = if StatusFlags.isSet cpu.P StatusFlags.C then 1uy else 0uy
        let newC = (cpu.A &&& 0x80uy) <> 0uy
        let v = ((cpu.A <<< 1) ||| oldC) &&& 0xFFuy
        cpu.P <- cpu.P |> sf StatusFlags.C newC
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let rolM (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let cpu = ctx.Cpu
        let oldC = if StatusFlags.isSet cpu.P StatusFlags.C then 1uy else 0uy
        let newC = (m &&& 0x80uy) <> 0uy
        let v = ((m <<< 1) ||| oldC) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore
        cpu.P <- cpu.P |> sf StatusFlags.C newC
        setNZ cpu v |> ignore
        ok ctx

    let rorA (ctx: CpuStepContext) _ =
        let cpu = ctx.Cpu

        let oldC =
            if StatusFlags.isSet cpu.P StatusFlags.C then
                0x80uy
            else
                0uy

        let newC = (cpu.A &&& 0x01uy) <> 0uy
        let v = (cpu.A >>> 1) ||| oldC
        cpu.P <- cpu.P |> sf StatusFlags.C newC
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let rorM (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let cpu = ctx.Cpu

        let oldC =
            if StatusFlags.isSet cpu.P StatusFlags.C then
                0x80uy
            else
                0uy

        let newC = (m &&& 0x01uy) <> 0uy
        let v = (m >>> 1) ||| oldC
        Bus.write ctx.Bus r.Address v |> ignore
        cpu.P <- cpu.P |> sf StatusFlags.C newC
        setNZ cpu v |> ignore
        ok ctx


    let private cmpReg (reg: byte) (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let result = int reg - int m
        let cpu = ctx.Cpu

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (reg >= m)
            |> sf StatusFlags.Z (reg = m)
            |> sf StatusFlags.N ((result &&& 0x80) <> 0)

        ok ctx

    let cmp ctx r = cmpReg ctx.Cpu.A ctx r
    let cpx ctx r = cmpReg ctx.Cpu.X ctx r
    let cpy ctx r = cmpReg ctx.Cpu.Y ctx r


    let private branch (cond: bool) (ctx: CpuStepContext) (r: AddressResolution) =
        if not cond then
            ok ctx
        else
            let cpu = ctx.Cpu
            let next = cpu.PC
            let crossed = (r.Address &&& 0xFF00us) <> (next &&& 0xFF00us)
            let extra = if crossed then 2.0 else 1.0

            if Bus.isIo next then
                Bus.keepLinesBeforeLastCycle ctx.Bus
                let held = Bus.irqPolled ctx.Bus
                Bus.readValue ctx.Bus next |> ignore

                if crossed then
                    Bus.readValue ctx.Bus ((next &&& 0xFF00us) ||| (r.Address &&& 0x00FFus))
                    |> ignore

                    if held then
                        Bus.holdIrqLine ctx.Bus

            cpu.PC <- r.Address
            cpu.Cycles <- cpu.Cycles + extra
            ok ctx

    let bcc ctx r =
        branch (not (StatusFlags.isSet ctx.Cpu.P StatusFlags.C)) ctx r

    let bcs ctx r =
        branch (StatusFlags.isSet ctx.Cpu.P StatusFlags.C) ctx r

    let beq ctx r =
        branch (StatusFlags.isSet ctx.Cpu.P StatusFlags.Z) ctx r

    let bne ctx r =
        branch (not (StatusFlags.isSet ctx.Cpu.P StatusFlags.Z)) ctx r

    let bmi ctx r =
        branch (StatusFlags.isSet ctx.Cpu.P StatusFlags.N) ctx r

    let bpl ctx r =
        branch (not (StatusFlags.isSet ctx.Cpu.P StatusFlags.N)) ctx r

    let bvc ctx r =
        branch (not (StatusFlags.isSet ctx.Cpu.P StatusFlags.V)) ctx r

    let bvs ctx r =
        branch (StatusFlags.isSet ctx.Cpu.P StatusFlags.V) ctx r


    let jmp (ctx: CpuStepContext) (r: AddressResolution) =
        ctx.Cpu.PC <- r.Address
        ok ctx

    let passStack (ctx: CpuStepContext) : unit =
        Bus.passCycle ctx.Bus (0x0100us + uint16 ctx.Cpu.SP)

    let private passOperand (ctx: CpuStepContext) : unit =
        if not (Bus.isIo ctx.Cpu.PC) then
            Bus.passCycle ctx.Bus ctx.Cpu.PC

    let jsr (ctx: CpuStepContext) (r: AddressResolution) =
        let cpu = ctx.Cpu
        let last = cpu.PC - 1us
        let lo = Bus.readValue ctx.Bus (last - 1us)
        passStack ctx
        push16 ctx last |> ignore
        let hi = Bus.readValue ctx.Bus last
        r.Address <- uint16 lo ||| (uint16 hi <<< 8)
        r.ExtraCycles <- 0
        cpu.PC <- r.Address
        ok ctx

    let returnFetch (ctx: CpuStepContext) (addr: uint16) =
        if Bus.isIo addr then
            Bus.readValue ctx.Bus addr |> ignore

    let rts (ctx: CpuStepContext) _ =
        passOperand ctx
        passStack ctx
        let ctx', addr = pop16 ctx
        returnFetch ctx' addr
        ctx'.Cpu.PC <- addr + 1us
        ok ctx'

    let rti (ctx: CpuStepContext) _ =
        passOperand ctx
        passStack ctx
        let ctx1, p = pop8 ctx
        let ctx2, addr = pop16 ctx1
        let p' = (p &&& ~~~StatusFlags.B) ||| StatusFlags.U
        ctx2.Cpu.PC <- addr
        ctx2.Cpu.P <- p'
        ok ctx2


    let pha (ctx: CpuStepContext) _ =
        passOperand ctx
        ok (push8 ctx ctx.Cpu.A)

    let pla (ctx: CpuStepContext) _ =
        passOperand ctx
        passStack ctx
        let ctx', v = pop8 ctx
        ctx'.Cpu.A <- v
        setNZ ctx'.Cpu v |> ignore
        ok ctx'

    let php (ctx: CpuStepContext) _ =
        passOperand ctx
        let p = ctx.Cpu.P |> StatusFlags.set StatusFlags.B |> StatusFlags.set StatusFlags.U
        ok (push8 ctx p)

    let plp (ctx: CpuStepContext) _ =
        passOperand ctx
        passStack ctx
        let ctx', p = pop8 ctx
        let p' = (p &&& ~~~StatusFlags.B) ||| StatusFlags.U
        ctx'.Cpu.P <- p'
        ok ctx'


    let clc (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.clear ctx.Cpu.P StatusFlags.C
        ok ctx

    let sec (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.set ctx.Cpu.P StatusFlags.C
        ok ctx

    let cld (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.clear ctx.Cpu.P StatusFlags.D
        ok ctx

    let sed (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.set ctx.Cpu.P StatusFlags.D
        ok ctx

    let cli (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.clear ctx.Cpu.P StatusFlags.I
        ok ctx

    let sei (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.set ctx.Cpu.P StatusFlags.I
        ok ctx

    let clv (ctx: CpuStepContext) _ =
        ctx.Cpu.P <- StatusFlags.clear ctx.Cpu.P StatusFlags.V
        ok ctx


    let nop (ctx: CpuStepContext) _ = ok ctx

    let nopRead (ctx: CpuStepContext) (r: AddressResolution) =
        let _ = Bus.readValue ctx.Bus r.Address
        ok ctx

    let brk (ctx: CpuStepContext) (r: AddressResolution) =
        Bus.readValue ctx.Bus r.Address |> ignore
        Interrupt.service ctx Interrupt.VectorIrq true 0.0 |> ignore
        ValueNone


    let sax (ctx: CpuStepContext) (r: AddressResolution) =
        Bus.write ctx.Bus r.Address (ctx.Cpu.A &&& ctx.Cpu.X) |> ignore
        ok ctx

    let lax (ctx: CpuStepContext) (r: AddressResolution) =
        let v = Bus.readValue ctx.Bus r.Address
        ctx.Cpu.A <- v
        ctx.Cpu.X <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx

    let dcp (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let v = (m - 1uy) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore
        let cpu = ctx.Cpu
        let result = int cpu.A - int v

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (cpu.A >= v)
            |> sf StatusFlags.Z (cpu.A = v)
            |> sf StatusFlags.N ((result &&& 0x80) <> 0)

        ok ctx

    let isc (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let v = (m + 1uy) &&& 0xFFuy
        Bus.write ctx.Bus r.Address v |> ignore
        let cpu = ctx.Cpu
        let mInv = ~~~v &&& 0xFFuy
        let a = uint16 cpu.A
        let c = if StatusFlags.isSet cpu.P StatusFlags.C then 1us else 0us
        let result = a + uint16 mInv + c
        let result8 = byte result
        let ov = ((cpu.A ^^^ result8) &&& (mInv ^^^ result8) &&& 0x80uy) <> 0uy
        cpu.A <- result8

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (result > 0xFFus)
            |> sf StatusFlags.V ov
            |> sf StatusFlags.N ((result8 &&& 0x80uy) <> 0uy)
            |> sf StatusFlags.Z (result8 = 0uy)

        ok ctx

    let slo (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let c = (m &&& 0x80uy) <> 0uy
        let shifted = (m <<< 1) &&& 0xFFuy
        Bus.write ctx.Bus r.Address shifted |> ignore
        let cpu = ctx.Cpu
        let v = cpu.A ||| shifted
        cpu.P <- cpu.P |> sf StatusFlags.C c
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let rla (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let cpu = ctx.Cpu
        let oldC = if StatusFlags.isSet cpu.P StatusFlags.C then 1uy else 0uy
        let newC = (m &&& 0x80uy) <> 0uy
        let rotated = ((m <<< 1) ||| oldC) &&& 0xFFuy
        Bus.write ctx.Bus r.Address rotated |> ignore
        let v = cpu.A &&& rotated
        cpu.P <- cpu.P |> sf StatusFlags.C newC
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let sre (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let c = (m &&& 0x01uy) <> 0uy
        let shifted = m >>> 1
        Bus.write ctx.Bus r.Address shifted |> ignore
        let cpu = ctx.Cpu
        let v = cpu.A ^^^ shifted
        cpu.P <- cpu.P |> sf StatusFlags.C c
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let rra (ctx: CpuStepContext) (r: AddressResolution) =
        let m = rmwRead ctx.Bus r.Address
        let cpu = ctx.Cpu

        let oldC =
            if StatusFlags.isSet cpu.P StatusFlags.C then
                0x80uy
            else
                0uy

        let rorC = (m &&& 0x01uy) <> 0uy
        let rotated = (m >>> 1) ||| oldC
        Bus.write ctx.Bus r.Address rotated |> ignore
        let a = uint16 cpu.A
        let c = if rorC then 1us else 0us
        let result = a + uint16 rotated + c
        let result8 = byte result
        let ov = ((cpu.A ^^^ result8) &&& (rotated ^^^ result8) &&& 0x80uy) <> 0uy
        cpu.A <- result8

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (result > 0xFFus)
            |> sf StatusFlags.V ov
            |> sf StatusFlags.N ((result8 &&& 0x80uy) <> 0uy)
            |> sf StatusFlags.Z (result8 = 0uy)

        ok ctx

    let anc (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let v = cpu.A &&& m
        cpu.P <- cpu.P |> sf StatusFlags.C ((v &&& 0x80uy) <> 0uy)
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let alr (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let andVal = ctx.Cpu.A &&& m
        let c = (andVal &&& 0x01uy) <> 0uy
        let cpu = ctx.Cpu
        let v = andVal >>> 1
        cpu.P <- cpu.P |> sf StatusFlags.C c
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let arr (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let andVal = cpu.A &&& m

        let oldC =
            if StatusFlags.isSet cpu.P StatusFlags.C then
                0x80uy
            else
                0uy

        let v = (andVal >>> 1) ||| oldC
        let bit6 = (v &&& 0x40uy) <> 0uy
        let bit5 = (v &&& 0x20uy) <> 0uy
        cpu.P <- cpu.P |> sf StatusFlags.C bit6 |> sf StatusFlags.V (bit6 <> bit5)
        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx


    let atx (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address

        ctx.Cpu.A <- m
        ctx.Cpu.X <- m
        setNZ ctx.Cpu m |> ignore
        ok ctx

    let ane (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let v = (cpu.A ||| 0xEEuy) &&& cpu.X &&& m

        cpu.A <- v
        setNZ cpu v |> ignore
        ok ctx

    let axs (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let cpu = ctx.Cpu
        let ax = cpu.A &&& cpu.X
        let result = (int ax - int m) &&& 0xFF

        cpu.X <- byte result

        cpu.P <-
            cpu.P
            |> sf StatusFlags.C (ax >= m)
            |> sf StatusFlags.Z (result = 0)
            |> sf StatusFlags.N ((result &&& 0x80) <> 0)

        ok ctx

    let private shIndexed (indexReg: byte) (valueReg: byte) (ctx: CpuStepContext) (r: AddressResolution) =
        let eff = int r.Address
        let baseAddr = (eff - int indexReg) &&& 0xFFFF
        let pageCrossed = (baseAddr &&& 0xFF00) <> (eff &&& 0xFF00)
        let beforeCarry = uint16 ((baseAddr &&& 0xFF00) ||| (eff &&& 0xFF))

        let value =
            if Bus.haltsDuringRead ctx.Bus beforeCarry then
                valueReg
            else
                valueReg &&& byte (((baseAddr >>> 8) + 1) &&& 0xFF)

        let hi =
            if pageCrossed then
                (eff >>> 8) &&& int valueReg
            else
                eff >>> 8

        let addr = uint16 (((hi &&& 0xFF) <<< 8) ||| (eff &&& 0xFF))

        Bus.write ctx.Bus addr value |> ignore
        ok ctx

    let shy (ctx: CpuStepContext) (r: AddressResolution) = shIndexed ctx.Cpu.X ctx.Cpu.Y ctx r

    let shx (ctx: CpuStepContext) (r: AddressResolution) = shIndexed ctx.Cpu.Y ctx.Cpu.X ctx r

    let sha (ctx: CpuStepContext) (r: AddressResolution) =
        shIndexed ctx.Cpu.Y (ctx.Cpu.A &&& ctx.Cpu.X) ctx r

    let tas (ctx: CpuStepContext) (r: AddressResolution) =
        let ax = ctx.Cpu.A &&& ctx.Cpu.X

        ctx.Cpu.SP <- ax
        shIndexed ctx.Cpu.Y ax ctx r

    let las (ctx: CpuStepContext) (r: AddressResolution) =
        let m = Bus.readValue ctx.Bus r.Address
        let v = m &&& ctx.Cpu.SP

        ctx.Cpu.A <- v
        ctx.Cpu.X <- v
        ctx.Cpu.SP <- v
        setNZ ctx.Cpu v |> ignore
        ok ctx
