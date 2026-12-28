namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper93 =

    [<Literal>]
    let private Bank16 = 0x4000

    type State = { PrgBank: int; ChrEnabled: bool }

    let initial: State = { PrgBank = 0; ChrEnabled = true }

    let write (_state: State) (value: byte) : State =
        { PrgBank = (int value >>> 4) &&& 0x07
          ChrEnabled = (int value &&& 0x01) = 1 }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBanks - 1
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.PrgBank % numBanks) * Bank16 + (a - 0x8000)
            else
                last * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBanks - 1

        Array.init 4 (fun r ->
            let bankBase =
                if r < 2 then
                    (state.PrgBank % numBanks) * Bank16
                else
                    last * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)
