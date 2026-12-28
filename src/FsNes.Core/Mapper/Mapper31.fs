namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper31 =

    [<Literal>]
    let private Page = 0x1000

    [<NoComparison>]
    type State = { Banks: byte[] }

    let initial () : State =
        { Banks = [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0xFFuy |] }

    let isRegister (addr: uint16) : bool = addr >= 0x5000us && addr < 0x6000us

    let write (state: State) (addr: uint16) (value: byte) : State =
        if isRegister addr then
            let banks = Array.copy state.Banks
            banks.[int addr &&& 7] <- value
            { Banks = banks }
        else
            state

    let private offset (state: State) (cart: Cartridge) (window: int) : int =
        let pages = max 1 (cart.PrgRom.Length / Page)
        (int state.Banks.[window] % pages) * Page

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let a = int addr - 0x8000
        cart.PrgRom.[offset state cart (a / Page) + (a &&& (Page - 1))]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> offset state cart (r * 2))
