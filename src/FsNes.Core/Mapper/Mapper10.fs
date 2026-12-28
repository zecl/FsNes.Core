namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper10 =

    [<Literal>]
    let private Bank16 = 0x4000

    type State =
        { PrgBank: int
          Mirror: NametableMirror }

    let initial: State = { PrgBank = 0; Mirror = Vertical }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF000 with
        | 0xA000 ->
            { state with
                PrgBank = int value &&& 0x0F }
        | 0xF000 ->
            { state with
                Mirror = (if value &&& 1uy = 0uy then Vertical else Horizontal) }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBank16 - 1
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.PrgBank % numBank16) * Bank16 + (a - 0x8000)
            else
                last * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBank16 - 1

        Array.init 4 (fun r ->
            let bankBase =
                if r < 2 then
                    (state.PrgBank % numBank16) * Bank16
                else
                    last * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let mirror (state: State) : NametableMirror = state.Mirror
