namespace FsNes.Core.Cpu

open FsNes.Core.Bus

type DummyReadPolicy =
    | NoDummyRead
    | ReadCross
    | AlwaysIndexed

[<NoComparison; NoEquality>]
type InstructionEntry =
    { Mnemonic: string
      Mode: AddressingMode
      BaseCycles: int
      HasPagePenalty: bool
      DummyRead: DummyReadPolicy
      OperandSize: int
      Execute: CpuStepContext -> AddressResolution -> CpuError voption }

module Instruction =
    let operandSize (mode: AddressingMode) =
        match mode with
        | Implied
        | Accumulator -> 0
        | Immediate
        | ZeroPage
        | ZeroPageX
        | ZeroPageY
        | IndirectX
        | IndirectY
        | Relative -> 1
        | Absolute
        | AbsoluteX
        | AbsoluteY
        | Indirect -> 2
