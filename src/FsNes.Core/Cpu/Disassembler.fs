namespace FsNes.Core.Cpu

type DisasmLine =
    { Address: uint16
      Bytes: string
      Text: string
      Length: int
      Mode: AddressingMode }

module Disassembler =

    let private operandText (peek: uint16 -> byte) (addr: uint16) (mode: AddressingMode) : string =
        let b1 () = peek (addr + 1us)

        let abs () =
            uint16 (b1 ()) ||| (uint16 (peek (addr + 2us)) <<< 8)

        match mode with
        | Implied -> ""
        | Accumulator -> "A"
        | Immediate -> sprintf "#$%02X" (b1 ())
        | ZeroPage -> sprintf "$%02X" (b1 ())
        | ZeroPageX -> sprintf "$%02X,X" (b1 ())
        | ZeroPageY -> sprintf "$%02X,Y" (b1 ())
        | Absolute -> sprintf "$%04X" (abs ())
        | AbsoluteX -> sprintf "$%04X,X" (abs ())
        | AbsoluteY -> sprintf "$%04X,Y" (abs ())
        | Indirect -> sprintf "($%04X)" (abs ())
        | IndirectX -> sprintf "($%02X,X)" (b1 ())
        | IndirectY -> sprintf "($%02X),Y" (b1 ())
        | Relative ->
            let off = sbyte (b1 ())
            let target = addr + 2us + uint16 (int16 off)
            sprintf "$%04X" target

    let disassembleOne (peek: uint16 -> byte) (addr: uint16) : DisasmLine =
        let opcode = peek addr

        match OpcodeTable.entry (int opcode) with
        | None ->
            { Address = addr
              Bytes = sprintf "%02X" opcode
              Text = sprintf ".byte $%02X" opcode
              Length = 1
              Mode = Implied }
        | Some entry ->
            let len = Instruction.operandSize entry.Mode + 1

            let bytesStr =
                [ for i in 0 .. len - 1 -> sprintf "%02X" (peek (addr + uint16 i)) ]
                |> String.concat " "

            let opText = operandText peek addr entry.Mode

            let text =
                if opText = "" then
                    entry.Mnemonic
                else
                    sprintf "%s %s" entry.Mnemonic opText

            { Address = addr
              Bytes = bytesStr
              Text = text
              Length = len
              Mode = entry.Mode }

    let disassembleForward (peek: uint16 -> byte) (startAddr: uint16) (count: int) : DisasmLine list =
        let rec loop addr n acc =
            if n <= 0 then
                List.rev acc
            else
                let line = disassembleOne peek addr
                loop (addr + uint16 line.Length) (n - 1) (line :: acc)

        loop startAddr count []
