namespace FsNes.Core.Mapper

open FsNes.Core.Ppu

module Mapper48 =

    [<Literal>]
    let IrqDelayCpuCycles = 4

    let write (state: Mapper33.State) (addr: uint16) (value: byte) : Mapper33.State =
        match int addr &&& 0xE003 with
        | 0x8000
        | 0x8001 ->
            let prg = Array.copy state.Prg
            prg.[int addr &&& 0x01] <- value &&& 0x3Fuy
            { state with Prg = prg }
        | 0x8002
        | 0x8003 ->
            let chr = Array.copy state.Chr2K
            chr.[(int addr &&& 0x03) - 2] <- value
            { state with Chr2K = chr }
        | 0xA000
        | 0xA001
        | 0xA002
        | 0xA003 ->
            let chr = Array.copy state.Chr1K
            chr.[int addr &&& 0x03] <- value
            { state with Chr1K = chr }
        | 0xE000 ->
            { state with
                Mirror = (if value &&& 0x40uy = 0x40uy then Horizontal else Vertical) }
        | _ -> state
