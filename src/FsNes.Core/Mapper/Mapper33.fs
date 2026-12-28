namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper33 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Prg: byte[]
          Chr2K: byte[]
          Chr1K: byte[]
          Mirror: NametableMirror }

    let initial (mirror: NametableMirror) : State =
        { Prg = Array.zeroCreate 2
          Chr2K = Array.zeroCreate 2
          Chr1K = Array.zeroCreate 4
          Mirror = mirror }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xA003 with
        | 0x8000 ->
            let prg = Array.copy state.Prg
            prg.[0] <- value &&& 0x3Fuy

            { state with
                Prg = prg
                Mirror = (if value &&& 0x40uy = 0x40uy then Horizontal else Vertical) }
        | 0x8001 ->
            let prg = Array.copy state.Prg
            prg.[1] <- value &&& 0x3Fuy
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
        | _ -> state

    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        match region with
        | 0 -> int state.Prg.[0] % numBank8
        | 1 -> int state.Prg.[1] % numBank8
        | 2 -> max 0 (numBank8 - 2)
        | _ -> numBank8 - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let region = (int addr - 0x8000) / Bank8
        let bank8 = prgBank8 state numBank8 region
        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        Array.init 4 (fun region -> (prgBank8 state numBank8 region * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        [| for r in 0..1 do
               let b = int state.Chr2K.[r] * 2
               yield (b % numChr1k) * Chr1k
               yield ((b + 1) % numChr1k) * Chr1k
           for r in 0..3 do
               yield (int state.Chr1K.[r] % numChr1k) * Chr1k |]


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        for r in 0..1 do
            let b = int state.Chr2K.[r] * 2
            buf.[r * 2] <- (b % numChr1k) * Chr1k
            buf.[r * 2 + 1] <- ((b + 1) % numChr1k) * Chr1k

        for r in 0..3 do
            buf.[r + 4] <- (int state.Chr1K.[r] % numChr1k) * Chr1k

    let mirrorMode (state: State) : NametableMirror = state.Mirror
