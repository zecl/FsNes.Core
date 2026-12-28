namespace FsNes.Core.Cpu

type AddressingMode =
    | Implied
    | Accumulator
    | Immediate
    | ZeroPage
    | ZeroPageX
    | ZeroPageY
    | Absolute
    | AbsoluteX
    | AbsoluteY
    | Indirect
    | IndirectX
    | IndirectY
    | Relative

type AddressResolution =
    { mutable Address: uint16
      mutable ExtraCycles: int }
