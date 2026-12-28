namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Fme7 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Command: int
          Chr: byte[]
          Prg: byte[]
          WorkRam: byte
          Mirror: int }

    let initial: State =
        { Command = 0
          Chr = Array.zeroCreate 8
          Prg = Array.zeroCreate 3
          WorkRam = 0uy
          Mirror = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xE000 with
        | 0x8000 ->
            { state with
                Command = int value &&& 0x0F }
        | 0xA000 ->
            match state.Command with
            | c when c <= 7 ->
                let chr = Array.copy state.Chr
                chr.[c] <- value
                { state with Chr = chr }
            | 8 -> { state with WorkRam = value }
            | 9
            | 10
            | 11 ->
                let prg = Array.copy state.Prg
                prg.[state.Command - 9] <- value &&& 0x3Fuy
                { state with Prg = prg }
            | 12 ->
                { state with
                    Mirror = int value &&& 0x03 }
            | _ -> state
        | _ -> state

    let isRamMode (state: State) : bool = state.WorkRam &&& 0x40uy <> 0uy

    let ramEnabled (state: State) : bool = (state.WorkRam &&& 0xC0uy) = 0xC0uy

    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        match region with
        | 0 -> (int state.Prg.[0] &&& 0x3F) % numBank8
        | 1 -> (int state.Prg.[1] &&& 0x3F) % numBank8
        | 2 -> (int state.Prg.[2] &&& 0x3F) % numBank8
        | _ -> numBank8 - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let region = (int addr - 0x8000) / Bank8
        let bank8 = prgBank8 state numBank8 region
        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let read6000Rom (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let bank8 = (int state.WorkRam &&& 0x3F) % numBank8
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
        | 0 -> Vertical
        | 1 -> Horizontal
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper
