namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper67 =


    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr2k = 0x800

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Chr: byte[]
          PrgBank: byte
          Mirror: byte }

    let initial: State =
        { Chr = Array.zeroCreate 4
          PrgBank = 0uy
          Mirror = 0uy }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF800 with
        | 0x8800
        | 0x9800
        | 0xA800
        | 0xB800 ->
            let reg = (int addr >>> 12) - 8
            let chr = Array.copy state.Chr
            chr.[reg] <- value
            { state with Chr = chr }
        | 0xE800 -> { state with Mirror = value &&& 0x03uy }
        | 0xF800 -> { state with PrgBank = value }
        | 0x8000 -> state
        | _ -> state

    let private prgBank16 (state: State) (numBank16: int) (addr: uint16) : int =
        if addr < 0xC000us then
            int state.PrgBank % numBank16
        else
            numBank16 - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let bank16 = prgBank16 state numBank16 addr
        cart.PrgRom.[(bank16 * Bank16 + (int addr &&& 0x3FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let sw = (int state.PrgBank % numBank16) * Bank16
        let fixedLast = (numBank16 - 1) * Bank16

        [| sw; sw + Bank8; fixedLast; fixedLast + Bank8 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        [| for r in 0..3 do
               let bank2k = int state.Chr.[r] % numChr2k
               yield bank2k * Chr2k
               yield bank2k * Chr2k + Chr1k |]

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        for r in 0..3 do
            let bank2k = int state.Chr.[r] % numChr2k
            buf.[r * 2] <- bank2k * Chr2k
            buf.[r * 2 + 1] <- bank2k * Chr2k + Chr1k

    let mirrorMode (state: State) =
        match state.Mirror with
        | 0uy -> Vertical
        | 1uy -> Horizontal
        | 2uy -> SingleScreenLower
        | _ -> SingleScreenUpper
