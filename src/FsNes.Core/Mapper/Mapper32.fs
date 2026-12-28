namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper32 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Prg: byte[]
          Chr: byte[]
          Mode: int
          Mirror: NametableMirror }

    let initial (mirror: NametableMirror) : State =
        { Prg = Array.zeroCreate 2
          Chr = Array.zeroCreate 8
          Mode = 0
          Mirror = mirror }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF000 with
        | 0x8000 ->
            let prg = Array.copy state.Prg
            prg.[0] <- value &&& 0x1Fuy
            { state with Prg = prg }
        | 0x9000 ->
            { state with
                Mode = (int value &&& 0x02) >>> 1
                Mirror = (if value &&& 0x01uy = 0x01uy then Horizontal else Vertical) }
        | 0xA000 ->
            let prg = Array.copy state.Prg
            prg.[1] <- value &&& 0x1Fuy
            { state with Prg = prg }
        | 0xB000 ->
            let chr = Array.copy state.Chr
            chr.[int addr &&& 0x07] <- value
            { state with Chr = chr }
        | _ -> state

    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        match region, state.Mode with
        | 0, 0 -> int state.Prg.[0] % numBank8
        | 0, _ -> max 0 (numBank8 - 2)
        | 1, _ -> int state.Prg.[1] % numBank8
        | 2, 0 -> max 0 (numBank8 - 2)
        | 2, _ -> int state.Prg.[0] % numBank8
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
        Array.init 8 (fun i -> (int state.Chr.[i] % numChr1k) * Chr1k)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        for i in 0..7 do
            buf.[i] <- (int state.Chr.[i] % numChr1k) * Chr1k

    let mirrorMode (state: State) : NametableMirror = state.Mirror
