namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper65 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Prg: byte[]
          Chr: byte[]
          Mirror: int }

    let initial: State =
        { Prg = [| 0uy; 1uy; 0xFEuy |]
          Chr = Array.zeroCreate 8
          Mirror = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF007 with
        | 0x8000 ->
            let prg = Array.copy state.Prg
            prg.[0] <- value
            { state with Prg = prg }
        | 0x9001 ->
            { state with
                Mirror = (if value &&& 0x80uy <> 0uy then 1 else 0) }
        | 0xA000 ->
            let prg = Array.copy state.Prg
            prg.[1] <- value
            { state with Prg = prg }
        | 0xC000 ->
            let prg = Array.copy state.Prg
            prg.[2] <- value
            { state with Prg = prg }
        | r when r >= 0xB000 && r <= 0xB007 ->
            let chr = Array.copy state.Chr
            chr.[r &&& 0x07] <- value
            { state with Chr = chr }
        | _ -> state

    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        match region with
        | 0 -> int state.Prg.[0] % numBank8
        | 1 -> int state.Prg.[1] % numBank8
        | 2 -> int state.Prg.[2] % numBank8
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

    let mirrorMode (state: State) =
        match state.Mirror with
        | 1 -> Horizontal
        | _ -> Vertical
