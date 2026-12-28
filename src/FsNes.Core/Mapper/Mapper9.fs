namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper9 =


    [<Literal>]
    let private Bank8 = 0x2000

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
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let region = (int addr - 0x8000) / Bank8

        let bank8 =
            match region with
            | 0 -> state.PrgBank % numBank8
            | 1 -> max 0 (numBank8 - 3)
            | 2 -> max 0 (numBank8 - 2)
            | _ -> numBank8 - 1

        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)

        Array.init 4 (fun region ->
            let bank8 =
                match region with
                | 0 -> state.PrgBank % numBank8
                | 1 -> max 0 (numBank8 - 3)
                | 2 -> max 0 (numBank8 - 2)
                | _ -> numBank8 - 1

            (bank8 * Bank8) % cart.PrgRom.Length)

    let mirror (state: State) : NametableMirror = state.Mirror
