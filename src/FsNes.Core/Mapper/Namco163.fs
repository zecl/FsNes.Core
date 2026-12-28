namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Namco163 =

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Chr: byte[]; Nt: byte[]; Prg: byte[] }

    let initial: State =
        { Chr = Array.zeroCreate 8
          Nt = Array.zeroCreate 4
          Prg = Array.zeroCreate 3 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        let reg = (int addr - 0x8000) / 0x800

        if reg < 8 then
            let chr = Array.copy state.Chr
            chr.[reg] <- value
            { state with Chr = chr }
        elif reg < 12 then
            let nt = Array.copy state.Nt
            nt.[reg - 8] <- value
            { state with Nt = nt }
        elif reg < 15 then
            let prg = Array.copy state.Prg
            prg.[reg - 12] <- value
            { state with Prg = prg }
        else
            state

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

    module NtSrc =
        let ciram (bank: int) : int = -(bank + 1)

    let ntSources (state: State) (cart: Cartridge) : int[] =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        Array.init 4 (fun i ->
            let v = int state.Nt.[i]

            if v >= 0xE0 then
                NtSrc.ciram (v &&& 1)
            else
                (v % numChr1k) * Chr1k)
