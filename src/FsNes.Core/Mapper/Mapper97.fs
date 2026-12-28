namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper97 =


    [<Literal>]
    let private Bank16 = 0x4000

    type State =
        { PrgBank: int
          Mirror: NametableMirror }

    let private decodeMirror (value: byte) : NametableMirror =
        match int value >>> 6 with
        | 0 -> SingleScreenLower
        | 1 -> Horizontal
        | 2 -> Vertical
        | _ -> SingleScreenUpper

    let initial (mirror: NametableMirror) : State = { PrgBank = -1; Mirror = mirror }

    let write (state: State) (value: byte) : State =
        { PrgBank = int value &&& 0x0F
          Mirror = decodeMirror value }

    let private variableBank (state: State) (numBanks: int) : int =
        if state.PrgBank < 0 then
            numBanks - 1
        else
            state.PrgBank % numBanks

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                (numBanks - 1) * Bank16 + (a - 0x8000)
            else
                variableBank state numBanks * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)

        Array.init 4 (fun r ->
            let bankBase =
                if r < 2 then
                    (numBanks - 1) * Bank16
                else
                    variableBank state numBanks * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let mirrorMode (state: State) : NametableMirror = state.Mirror
