namespace FsNes.Core.Cpu

type PpuPos = { Scanline: int; Dot: int }

module CpuTrace =

    let private peek16zp (peek: uint16 -> byte) (zp: byte) : uint16 =
        let lo = peek (uint16 zp)
        let hi = peek (uint16 (zp + 1uy))
        uint16 lo ||| (uint16 hi <<< 8)

    let private peek16bug (peek: uint16 -> byte) (ptr: uint16) : uint16 =
        let lo = peek ptr
        let hi = peek ((ptr &&& 0xFF00us) ||| ((ptr + 1us) &&& 0x00FFus))
        uint16 lo ||| (uint16 hi <<< 8)

    let private annotation (cpu: CpuState) (peek: uint16 -> byte) (mnemonic: string) (mode: AddressingMode) : string =
        let pc = cpu.PC
        let b1 = peek (pc + 1us)

        let absAddr () =
            uint16 b1 ||| (uint16 (peek (pc + 2us)) <<< 8)

        match mode with
        | Immediate
        | Accumulator
        | Implied
        | Relative -> ""
        | ZeroPage -> sprintf " = %02X" (peek (uint16 b1))
        | ZeroPageX ->
            let ee = b1 + cpu.X
            sprintf " @ %02X = %02X" ee (peek (uint16 ee))
        | ZeroPageY ->
            let ee = b1 + cpu.Y
            sprintf " @ %02X = %02X" ee (peek (uint16 ee))
        | Absolute ->
            if mnemonic = "JMP" || mnemonic = "JSR" then
                ""
            else
                sprintf " = %02X" (peek (absAddr ()))
        | AbsoluteX ->
            let eeee = absAddr () + uint16 cpu.X
            sprintf " @ %04X = %02X" eeee (peek eeee)
        | AbsoluteY ->
            let eeee = absAddr () + uint16 cpu.Y
            sprintf " @ %04X = %02X" eeee (peek eeee)
        | Indirect -> sprintf " = %04X" (peek16bug peek (absAddr ()))
        | IndirectX ->
            let ee = b1 + cpu.X
            let aaaa = peek16zp peek ee
            sprintf " @ %02X = %04X = %02X" ee aaaa (peek aaaa)
        | IndirectY ->
            let aaaa = peek16zp peek b1
            let bbbb = aaaa + uint16 cpu.Y
            sprintf " = %04X @ %04X = %02X" aaaa bbbb (peek bbbb)

    let private tracePeek (peek: uint16 -> byte) (addr: uint16) : byte =
        if addr >= 0x4000us && addr <= 0x401Fus then
            0xFFuy
        else
            peek addr

    let formatLine (cpu: CpuState) (peek: uint16 -> byte) (ppu: PpuPos) : string =
        let peek = tracePeek peek
        let line = Disassembler.disassembleOne peek cpu.PC
        let mnemonic = line.Text.Split(' ').[0]

        let marked =
            if line.Text.StartsWith "*" then
                line.Text
            else
                " " + line.Text

        let disasm = marked + annotation cpu peek mnemonic line.Mode

        sprintf
            "%04X  %-8s %-33sA:%02X X:%02X Y:%02X P:%02X SP:%02X PPU:%3d,%3d CYC:%d"
            cpu.PC
            line.Bytes
            disasm
            cpu.A
            cpu.X
            cpu.Y
            cpu.P
            cpu.SP
            ppu.Scanline
            ppu.Dot
            (uint64 cpu.Cycles)
