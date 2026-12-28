namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper232 =

    [<Literal>]
    let private Bank16 = 0x4000

    type State = { Block: int; Page: int }

    let initial: State = { Block = 0; Page = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        if addr >= 0xC000us then
            { state with Page = int value &&& 0x03 }
        else
            { state with
                Block = (int value >>> 3) &&& 0x03 }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let bank16, off =
            if a < 0xC000 then
                ((state.Block <<< 2) ||| state.Page), (a - 0x8000)
            else
                ((state.Block <<< 2) ||| 3), (a - 0xC000)

        cart.PrgRom.[(bank16 % numBanks * Bank16 + off) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let cur = ((state.Block <<< 2) ||| state.Page) % numBanks
        let fixedB = ((state.Block <<< 2) ||| 3) % numBanks

        Array.init 4 (fun r ->
            let bank16, half = if r < 2 then cur, r else fixedB, r - 2
            (bank16 * Bank16 + half * 0x2000) % cart.PrgRom.Length)
