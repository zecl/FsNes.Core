namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper7 =

    type State = { Bank: int }

    [<Literal>]
    let private Bank32 = 0x8000

    let initial: State = { Bank = 0 }

    let write (state: State) (value: byte) : State = { state with Bank = int value }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank32)
        let bank = (state.Bank &&& 0x0F) % numBanks
        let offset = bank * Bank32 + (int addr - 0x8000)
        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank32)
        let bank = (state.Bank &&& 0x0F) % numBanks
        Array.init 4 (fun r -> (bank * Bank32 + r * 0x2000) % cart.PrgRom.Length)

    let mirror (state: State) : NametableMirror =
        if state.Bank &&& 0x10 <> 0 then
            SingleScreenUpper
        else
            SingleScreenLower
