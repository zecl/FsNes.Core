namespace FsNes.Core.Cpu

module StatusFlags =
    [<Literal>]
    let C = 0x01uy

    [<Literal>]
    let Z = 0x02uy

    [<Literal>]
    let I = 0x04uy

    [<Literal>]
    let D = 0x08uy

    [<Literal>]
    let B = 0x10uy

    [<Literal>]
    let U = 0x20uy

    [<Literal>]
    let V = 0x40uy

    [<Literal>]
    let N = 0x80uy

    let inline isSet (p: byte) (flag: byte) = p &&& flag <> 0uy
    let inline set (p: byte) (flag: byte) = p ||| flag
    let inline clear (p: byte) (flag: byte) = p &&& (~~~flag)

    let inline setIf (p: byte) (flag: byte) (cond: bool) =
        if cond then set p flag else clear p flag

type CpuState =
    { mutable A: byte
      mutable X: byte
      mutable Y: byte
      mutable SP: byte
      mutable PC: uint16
      mutable P: byte
      mutable Cycles: float
      mutable NmiPending: bool
      mutable IrqPending: bool
      mutable IrqDelay: int
      mutable IrqBypassMask: bool }

module CpuState =
    let create () =
        { A = 0uy
          X = 0uy
          Y = 0uy
          SP = 0xFDuy
          PC = 0x0000us
          P = StatusFlags.U ||| StatusFlags.I
          Cycles = 7.0
          NmiPending = false
          IrqPending = false
          IrqDelay = 0
          IrqBypassMask = false }

    let clone (s: CpuState) : CpuState =
        { A = s.A
          X = s.X
          Y = s.Y
          SP = s.SP
          PC = s.PC
          P = s.P
          Cycles = s.Cycles
          NmiPending = s.NmiPending
          IrqPending = s.IrqPending
          IrqDelay = s.IrqDelay
          IrqBypassMask = s.IrqBypassMask }

    let initial = create ()
