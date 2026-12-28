namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Vrc3 =


    [<Literal>]
    let private Bank16 = 0x4000

    type State = { Prg16: int }

    let initial: State = { Prg16 = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF000 with
        | 0xF000 ->
            { state with
                Prg16 = int value &&& 0x07 }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.Prg16 % numBank16) * Bank16 + (a - 0x8000)
            else
                (numBank16 - 1) * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let variable = state.Prg16 % numBank16
        let last = numBank16 - 1

        [| variable * Bank16
           variable * Bank16 + 0x2000
           last * Bank16
           last * Bank16 + 0x2000 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)
