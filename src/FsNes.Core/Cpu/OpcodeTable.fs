namespace FsNes.Core.Cpu

open FsNes.Core

module OpcodeTable =

    let private dummyPolicy (mode: AddressingMode) (isRead: bool) : DummyReadPolicy =
        match mode with
        | AbsoluteX
        | AbsoluteY
        | IndirectY -> if isRead then ReadCross else AlwaysIndexed
        | _ -> NoDummyRead

    let private e m mode cycles exec =
        Some
            { Mnemonic = m
              Mode = mode
              BaseCycles = cycles
              HasPagePenalty = true
              DummyRead = dummyPolicy mode true
              OperandSize = Instruction.operandSize mode
              Execute = exec }

    let private ew m mode cycles exec =
        Some
            { Mnemonic = m
              Mode = mode
              BaseCycles = cycles
              HasPagePenalty = false
              DummyRead = dummyPolicy mode false
              OperandSize = Instruction.operandSize mode
              Execute = exec }

    let private sh m mode cycles exec =
        ew m mode cycles exec
        |> Option.map (fun entry -> { entry with DummyRead = NoDummyRead })

    let internal table: InstructionEntry option[] =
        let t = Array.create 256 None

        t.[0xA9] <- e "LDA" Immediate 2 Execute.lda
        t.[0xA5] <- e "LDA" ZeroPage 3 Execute.lda
        t.[0xB5] <- e "LDA" ZeroPageX 4 Execute.lda
        t.[0xAD] <- e "LDA" Absolute 4 Execute.lda
        t.[0xBD] <- e "LDA" AbsoluteX 4 Execute.lda
        t.[0xB9] <- e "LDA" AbsoluteY 4 Execute.lda
        t.[0xA1] <- e "LDA" IndirectX 6 Execute.lda
        t.[0xB1] <- e "LDA" IndirectY 5 Execute.lda

        t.[0xA2] <- e "LDX" Immediate 2 Execute.ldx
        t.[0xA6] <- e "LDX" ZeroPage 3 Execute.ldx
        t.[0xB6] <- e "LDX" ZeroPageY 4 Execute.ldx
        t.[0xAE] <- e "LDX" Absolute 4 Execute.ldx
        t.[0xBE] <- e "LDX" AbsoluteY 4 Execute.ldx

        t.[0xA0] <- e "LDY" Immediate 2 Execute.ldy
        t.[0xA4] <- e "LDY" ZeroPage 3 Execute.ldy
        t.[0xB4] <- e "LDY" ZeroPageX 4 Execute.ldy
        t.[0xAC] <- e "LDY" Absolute 4 Execute.ldy
        t.[0xBC] <- e "LDY" AbsoluteX 4 Execute.ldy

        t.[0x85] <- e "STA" ZeroPage 3 Execute.sta
        t.[0x95] <- e "STA" ZeroPageX 4 Execute.sta
        t.[0x8D] <- e "STA" Absolute 4 Execute.sta
        t.[0x9D] <- ew "STA" AbsoluteX 5 Execute.sta
        t.[0x99] <- ew "STA" AbsoluteY 5 Execute.sta
        t.[0x81] <- e "STA" IndirectX 6 Execute.sta
        t.[0x91] <- ew "STA" IndirectY 6 Execute.sta

        t.[0x86] <- e "STX" ZeroPage 3 Execute.stx
        t.[0x96] <- e "STX" ZeroPageY 4 Execute.stx
        t.[0x8E] <- e "STX" Absolute 4 Execute.stx

        t.[0x84] <- e "STY" ZeroPage 3 Execute.sty
        t.[0x94] <- e "STY" ZeroPageX 4 Execute.sty
        t.[0x8C] <- e "STY" Absolute 4 Execute.sty

        t.[0xAA] <- e "TAX" Implied 2 Execute.tax
        t.[0xA8] <- e "TAY" Implied 2 Execute.tay
        t.[0x8A] <- e "TXA" Implied 2 Execute.txa
        t.[0x98] <- e "TYA" Implied 2 Execute.tya
        t.[0xBA] <- e "TSX" Implied 2 Execute.tsx
        t.[0x9A] <- e "TXS" Implied 2 Execute.txs

        t.[0x69] <- e "ADC" Immediate 2 Execute.adc
        t.[0x65] <- e "ADC" ZeroPage 3 Execute.adc
        t.[0x75] <- e "ADC" ZeroPageX 4 Execute.adc
        t.[0x6D] <- e "ADC" Absolute 4 Execute.adc
        t.[0x7D] <- e "ADC" AbsoluteX 4 Execute.adc
        t.[0x79] <- e "ADC" AbsoluteY 4 Execute.adc
        t.[0x61] <- e "ADC" IndirectX 6 Execute.adc
        t.[0x71] <- e "ADC" IndirectY 5 Execute.adc

        t.[0xE9] <- e "SBC" Immediate 2 Execute.sbc
        t.[0xE5] <- e "SBC" ZeroPage 3 Execute.sbc
        t.[0xF5] <- e "SBC" ZeroPageX 4 Execute.sbc
        t.[0xED] <- e "SBC" Absolute 4 Execute.sbc
        t.[0xFD] <- e "SBC" AbsoluteX 4 Execute.sbc
        t.[0xF9] <- e "SBC" AbsoluteY 4 Execute.sbc
        t.[0xE1] <- e "SBC" IndirectX 6 Execute.sbc
        t.[0xF1] <- e "SBC" IndirectY 5 Execute.sbc

        t.[0xE6] <- e "INC" ZeroPage 5 Execute.inc
        t.[0xF6] <- e "INC" ZeroPageX 6 Execute.inc
        t.[0xEE] <- e "INC" Absolute 6 Execute.inc
        t.[0xFE] <- ew "INC" AbsoluteX 7 Execute.inc
        t.[0xE8] <- e "INX" Implied 2 Execute.inx
        t.[0xC8] <- e "INY" Implied 2 Execute.iny

        t.[0xC6] <- e "DEC" ZeroPage 5 Execute.dec
        t.[0xD6] <- e "DEC" ZeroPageX 6 Execute.dec
        t.[0xCE] <- e "DEC" Absolute 6 Execute.dec
        t.[0xDE] <- ew "DEC" AbsoluteX 7 Execute.dec
        t.[0xCA] <- e "DEX" Implied 2 Execute.dex
        t.[0x88] <- e "DEY" Implied 2 Execute.dey

        t.[0x29] <- e "AND" Immediate 2 Execute.andOp
        t.[0x25] <- e "AND" ZeroPage 3 Execute.andOp
        t.[0x35] <- e "AND" ZeroPageX 4 Execute.andOp
        t.[0x2D] <- e "AND" Absolute 4 Execute.andOp
        t.[0x3D] <- e "AND" AbsoluteX 4 Execute.andOp
        t.[0x39] <- e "AND" AbsoluteY 4 Execute.andOp
        t.[0x21] <- e "AND" IndirectX 6 Execute.andOp
        t.[0x31] <- e "AND" IndirectY 5 Execute.andOp

        t.[0x09] <- e "ORA" Immediate 2 Execute.ora
        t.[0x05] <- e "ORA" ZeroPage 3 Execute.ora
        t.[0x15] <- e "ORA" ZeroPageX 4 Execute.ora
        t.[0x0D] <- e "ORA" Absolute 4 Execute.ora
        t.[0x1D] <- e "ORA" AbsoluteX 4 Execute.ora
        t.[0x19] <- e "ORA" AbsoluteY 4 Execute.ora
        t.[0x01] <- e "ORA" IndirectX 6 Execute.ora
        t.[0x11] <- e "ORA" IndirectY 5 Execute.ora

        t.[0x49] <- e "EOR" Immediate 2 Execute.eor
        t.[0x45] <- e "EOR" ZeroPage 3 Execute.eor
        t.[0x55] <- e "EOR" ZeroPageX 4 Execute.eor
        t.[0x4D] <- e "EOR" Absolute 4 Execute.eor
        t.[0x5D] <- e "EOR" AbsoluteX 4 Execute.eor
        t.[0x59] <- e "EOR" AbsoluteY 4 Execute.eor
        t.[0x41] <- e "EOR" IndirectX 6 Execute.eor
        t.[0x51] <- e "EOR" IndirectY 5 Execute.eor

        t.[0x24] <- e "BIT" ZeroPage 3 Execute.bit
        t.[0x2C] <- e "BIT" Absolute 4 Execute.bit

        t.[0x0A] <- e "ASL" Accumulator 2 Execute.aslA
        t.[0x06] <- e "ASL" ZeroPage 5 Execute.aslM
        t.[0x16] <- e "ASL" ZeroPageX 6 Execute.aslM
        t.[0x0E] <- e "ASL" Absolute 6 Execute.aslM
        t.[0x1E] <- ew "ASL" AbsoluteX 7 Execute.aslM

        t.[0x4A] <- e "LSR" Accumulator 2 Execute.lsrA
        t.[0x46] <- e "LSR" ZeroPage 5 Execute.lsrM
        t.[0x56] <- e "LSR" ZeroPageX 6 Execute.lsrM
        t.[0x4E] <- e "LSR" Absolute 6 Execute.lsrM
        t.[0x5E] <- ew "LSR" AbsoluteX 7 Execute.lsrM

        t.[0x2A] <- e "ROL" Accumulator 2 Execute.rolA
        t.[0x26] <- e "ROL" ZeroPage 5 Execute.rolM
        t.[0x36] <- e "ROL" ZeroPageX 6 Execute.rolM
        t.[0x2E] <- e "ROL" Absolute 6 Execute.rolM
        t.[0x3E] <- ew "ROL" AbsoluteX 7 Execute.rolM

        t.[0x6A] <- e "ROR" Accumulator 2 Execute.rorA
        t.[0x66] <- e "ROR" ZeroPage 5 Execute.rorM
        t.[0x76] <- e "ROR" ZeroPageX 6 Execute.rorM
        t.[0x6E] <- e "ROR" Absolute 6 Execute.rorM
        t.[0x7E] <- ew "ROR" AbsoluteX 7 Execute.rorM

        t.[0xC9] <- e "CMP" Immediate 2 Execute.cmp
        t.[0xC5] <- e "CMP" ZeroPage 3 Execute.cmp
        t.[0xD5] <- e "CMP" ZeroPageX 4 Execute.cmp
        t.[0xCD] <- e "CMP" Absolute 4 Execute.cmp
        t.[0xDD] <- e "CMP" AbsoluteX 4 Execute.cmp
        t.[0xD9] <- e "CMP" AbsoluteY 4 Execute.cmp
        t.[0xC1] <- e "CMP" IndirectX 6 Execute.cmp
        t.[0xD1] <- e "CMP" IndirectY 5 Execute.cmp

        t.[0xE0] <- e "CPX" Immediate 2 Execute.cpx
        t.[0xE4] <- e "CPX" ZeroPage 3 Execute.cpx
        t.[0xEC] <- e "CPX" Absolute 4 Execute.cpx

        t.[0xC0] <- e "CPY" Immediate 2 Execute.cpy
        t.[0xC4] <- e "CPY" ZeroPage 3 Execute.cpy
        t.[0xCC] <- e "CPY" Absolute 4 Execute.cpy

        t.[0x90] <- e "BCC" Relative 2 Execute.bcc
        t.[0xB0] <- e "BCS" Relative 2 Execute.bcs
        t.[0xF0] <- e "BEQ" Relative 2 Execute.beq
        t.[0xD0] <- e "BNE" Relative 2 Execute.bne
        t.[0x30] <- e "BMI" Relative 2 Execute.bmi
        t.[0x10] <- e "BPL" Relative 2 Execute.bpl
        t.[0x50] <- e "BVC" Relative 2 Execute.bvc
        t.[0x70] <- e "BVS" Relative 2 Execute.bvs

        t.[0x4C] <- e "JMP" Absolute 3 Execute.jmp
        t.[0x6C] <- e "JMP" Indirect 5 Execute.jmp
        t.[0x20] <- e "JSR" Absolute 6 Execute.jsr
        t.[0x60] <- e "RTS" Implied 6 Execute.rts
        t.[0x40] <- e "RTI" Implied 6 Execute.rti

        t.[0x48] <- e "PHA" Implied 3 Execute.pha
        t.[0x68] <- e "PLA" Implied 4 Execute.pla
        t.[0x08] <- e "PHP" Implied 3 Execute.php
        t.[0x28] <- e "PLP" Implied 4 Execute.plp

        t.[0x18] <- e "CLC" Implied 2 Execute.clc
        t.[0x38] <- e "SEC" Implied 2 Execute.sec
        t.[0xD8] <- e "CLD" Implied 2 Execute.cld
        t.[0xF8] <- e "SED" Implied 2 Execute.sed
        t.[0x58] <- e "CLI" Implied 2 Execute.cli
        t.[0x78] <- e "SEI" Implied 2 Execute.sei
        t.[0xB8] <- e "CLV" Implied 2 Execute.clv

        t.[0xEA] <- e "NOP" Implied 2 Execute.nop
        t.[0x00] <- e "BRK" Immediate 7 Execute.brk

        t.[0x1A] <- e "*NOP" Implied 2 Execute.nop
        t.[0x3A] <- e "*NOP" Implied 2 Execute.nop
        t.[0x5A] <- e "*NOP" Implied 2 Execute.nop
        t.[0x7A] <- e "*NOP" Implied 2 Execute.nop
        t.[0xDA] <- e "*NOP" Implied 2 Execute.nop
        t.[0xFA] <- e "*NOP" Implied 2 Execute.nop
        t.[0x80] <- e "*NOP" Immediate 2 Execute.nopRead
        t.[0x82] <- e "*NOP" Immediate 2 Execute.nopRead
        t.[0x89] <- e "*NOP" Immediate 2 Execute.nopRead
        t.[0xC2] <- e "*NOP" Immediate 2 Execute.nopRead
        t.[0xE2] <- e "*NOP" Immediate 2 Execute.nopRead
        t.[0x04] <- e "*NOP" ZeroPage 3 Execute.nopRead
        t.[0x44] <- e "*NOP" ZeroPage 3 Execute.nopRead
        t.[0x64] <- e "*NOP" ZeroPage 3 Execute.nopRead
        t.[0x0C] <- e "*NOP" Absolute 4 Execute.nopRead
        t.[0x14] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0x34] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0x54] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0x74] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0xD4] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0xF4] <- e "*NOP" ZeroPageX 4 Execute.nopRead
        t.[0x1C] <- e "*NOP" AbsoluteX 4 Execute.nopRead
        t.[0x3C] <- e "*NOP" AbsoluteX 4 Execute.nopRead
        t.[0x5C] <- e "*NOP" AbsoluteX 4 Execute.nopRead
        t.[0x7C] <- e "*NOP" AbsoluteX 4 Execute.nopRead
        t.[0xDC] <- e "*NOP" AbsoluteX 4 Execute.nopRead
        t.[0xFC] <- e "*NOP" AbsoluteX 4 Execute.nopRead

        t.[0x87] <- e "*SAX" ZeroPage 3 Execute.sax
        t.[0x97] <- e "*SAX" ZeroPageY 4 Execute.sax
        t.[0x8F] <- e "*SAX" Absolute 4 Execute.sax
        t.[0x83] <- e "*SAX" IndirectX 6 Execute.sax

        t.[0xA7] <- e "*LAX" ZeroPage 3 Execute.lax
        t.[0xB7] <- e "*LAX" ZeroPageY 4 Execute.lax
        t.[0xAF] <- e "*LAX" Absolute 4 Execute.lax
        t.[0xBF] <- e "*LAX" AbsoluteY 4 Execute.lax
        t.[0xA3] <- e "*LAX" IndirectX 6 Execute.lax
        t.[0xB3] <- e "*LAX" IndirectY 5 Execute.lax

        t.[0xC7] <- e "*DCP" ZeroPage 5 Execute.dcp
        t.[0xD7] <- e "*DCP" ZeroPageX 6 Execute.dcp
        t.[0xCF] <- e "*DCP" Absolute 6 Execute.dcp
        t.[0xDF] <- ew "*DCP" AbsoluteX 7 Execute.dcp
        t.[0xDB] <- ew "*DCP" AbsoluteY 7 Execute.dcp
        t.[0xC3] <- e "*DCP" IndirectX 8 Execute.dcp
        t.[0xD3] <- ew "*DCP" IndirectY 8 Execute.dcp

        t.[0xE7] <- e "*ISB" ZeroPage 5 Execute.isc
        t.[0xF7] <- e "*ISB" ZeroPageX 6 Execute.isc
        t.[0xEF] <- e "*ISB" Absolute 6 Execute.isc
        t.[0xFF] <- ew "*ISB" AbsoluteX 7 Execute.isc
        t.[0xFB] <- ew "*ISB" AbsoluteY 7 Execute.isc
        t.[0xE3] <- e "*ISB" IndirectX 8 Execute.isc
        t.[0xF3] <- ew "*ISB" IndirectY 8 Execute.isc

        t.[0x07] <- e "*SLO" ZeroPage 5 Execute.slo
        t.[0x17] <- e "*SLO" ZeroPageX 6 Execute.slo
        t.[0x0F] <- e "*SLO" Absolute 6 Execute.slo
        t.[0x1F] <- ew "*SLO" AbsoluteX 7 Execute.slo
        t.[0x1B] <- ew "*SLO" AbsoluteY 7 Execute.slo
        t.[0x03] <- e "*SLO" IndirectX 8 Execute.slo
        t.[0x13] <- ew "*SLO" IndirectY 8 Execute.slo

        t.[0x27] <- e "*RLA" ZeroPage 5 Execute.rla
        t.[0x37] <- e "*RLA" ZeroPageX 6 Execute.rla
        t.[0x2F] <- e "*RLA" Absolute 6 Execute.rla
        t.[0x3F] <- ew "*RLA" AbsoluteX 7 Execute.rla
        t.[0x3B] <- ew "*RLA" AbsoluteY 7 Execute.rla
        t.[0x23] <- e "*RLA" IndirectX 8 Execute.rla
        t.[0x33] <- ew "*RLA" IndirectY 8 Execute.rla

        t.[0x47] <- e "*SRE" ZeroPage 5 Execute.sre
        t.[0x57] <- e "*SRE" ZeroPageX 6 Execute.sre
        t.[0x4F] <- e "*SRE" Absolute 6 Execute.sre
        t.[0x5F] <- ew "*SRE" AbsoluteX 7 Execute.sre
        t.[0x5B] <- ew "*SRE" AbsoluteY 7 Execute.sre
        t.[0x43] <- e "*SRE" IndirectX 8 Execute.sre
        t.[0x53] <- ew "*SRE" IndirectY 8 Execute.sre

        t.[0x67] <- e "*RRA" ZeroPage 5 Execute.rra
        t.[0x77] <- e "*RRA" ZeroPageX 6 Execute.rra
        t.[0x6F] <- e "*RRA" Absolute 6 Execute.rra
        t.[0x7F] <- ew "*RRA" AbsoluteX 7 Execute.rra
        t.[0x7B] <- ew "*RRA" AbsoluteY 7 Execute.rra
        t.[0x63] <- e "*RRA" IndirectX 8 Execute.rra
        t.[0x73] <- ew "*RRA" IndirectY 8 Execute.rra

        t.[0x0B] <- e "*ANC" Immediate 2 Execute.anc
        t.[0x2B] <- e "*ANC" Immediate 2 Execute.anc
        t.[0x4B] <- e "*ALR" Immediate 2 Execute.alr
        t.[0x6B] <- e "*ARR" Immediate 2 Execute.arr
        t.[0xEB] <- e "*SBC" Immediate 2 Execute.sbc

        t.[0xAB] <- e "*ATX" Immediate 2 Execute.atx
        t.[0xCB] <- e "*AXS" Immediate 2 Execute.axs
        t.[0x9C] <- sh "*SHY" AbsoluteX 5 Execute.shy
        t.[0x9E] <- sh "*SHX" AbsoluteY 5 Execute.shx

        t.[0x8B] <- e "*ANE" Immediate 2 Execute.ane
        t.[0x93] <- sh "*SHA" IndirectY 6 Execute.sha
        t.[0x9F] <- sh "*SHA" AbsoluteY 5 Execute.sha
        t.[0x9B] <- sh "*TAS" AbsoluteY 5 Execute.tas
        t.[0xBB] <- e "*LAS" AbsoluteY 4 Execute.las

        t

    let entry (op: int) : InstructionEntry option = table.[op]

#if !FABLE_COMPILER
    let private builtIn = Array.copy table

    let mutable private replaced = false

    let internal replace (op: int) (entry: InstructionEntry option) : unit =
        lock table (fun () ->
            table.[op] <- entry
            replaced <- not (Array.forall2 (fun a b -> obj.ReferenceEquals(a, b)) table builtIn))

    let internal allBuiltIn () = not replaced

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let isBuiltIn (op: int) =
        obj.ReferenceEquals(table.[op], builtIn.[op])

    let private fastEntries: InstructionEntry option[] =
        let never = builtIn.[0xEA] |> Option.map (fun entry -> { entry with Mnemonic = "" })
        let f = Array.create 256 never

        for op in
            [ 0x4C
              0xF0
              0xD0
              0xB0
              0x90
              0x10
              0x30
              0xE8
              0xC8
              0x88
              0xCA
              0xA5
              0xB5
              0xA9
              0x85
              0xC9
              0xAD
              0x8D
              0x2C
              0x29
              0x4A
              0x0A
              0x18
              0x38
              0xA0
              0xA2
              0xA6
              0x86
              0xAA
              0xA8
              0x8A
              0x98
              0x69
              0x20
              0x60
              0x48
              0x68
              0xBD
              0xB9
              0x9D
              0x99
              0xB1 ] do
            f.[op] <- builtIn.[op]

        f

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let isFast (op: int) =
        obj.ReferenceEquals(FastArray.itemUnchecked op table, FastArray.itemUnchecked op fastEntries)
#endif
