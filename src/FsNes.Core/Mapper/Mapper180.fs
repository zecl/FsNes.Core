namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper180 =

    [<Literal>]
    let private Bank16 = 0x4000

    type State = { PrgBank: int }

    let initial: State = { PrgBank = 0 }

    let write (state: State) (value: byte) : State =
        { state with
            PrgBank = int value &&& 0x07 }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                a - 0x8000
            else
                (state.PrgBank % numBanks) * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)

        Array.init 4 (fun r ->
            let bankBase = if r < 2 then 0 else (state.PrgBank % numBanks) * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)
