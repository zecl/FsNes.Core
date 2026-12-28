namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper71 =

    type State = { PrgBank: int }

    [<Literal>]
    let private Bank16 = 0x4000

    let initial: State = { PrgBank = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        if addr >= 0xC000us then
            { state with
                PrgBank = int value &&& 0x0F }
        else
            state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBanks - 1
        let a = int addr

        let offset =
            if a < 0xC000 then
                (((state.PrgBank % numBanks) + numBanks) % numBanks) * Bank16 + (a - 0x8000)
            else
                last * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let cur = ((state.PrgBank % numBanks) + numBanks) % numBanks
        let last = numBanks - 1

        Array.init 4 (fun r ->
            let bank16, half = if r < 2 then cur, r else last, r - 2
            (bank16 * Bank16 + half * 0x2000) % cart.PrgRom.Length)
