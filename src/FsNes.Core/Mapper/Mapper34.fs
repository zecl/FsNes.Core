namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper34 =


    [<Literal>]
    let private Bank32 = 0x8000

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    [<Literal>]
    let private Bank4 = 0x1000

    type State =
        { PrgBank: int
          ChrBank0: int
          ChrBank1: int }

    let initial: State =
        { PrgBank = 0
          ChrBank0 = 0
          ChrBank1 = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match addr with
        | 0x7FFDus -> { state with PrgBank = int value }
        | 0x7FFEus ->
            { state with
                ChrBank0 = int value &&& 0x0F }
        | 0x7FFFus ->
            { state with
                ChrBank1 = int value &&& 0x0F }
        | _ -> state

    let isBnrom (header: CartridgeHeader) : bool =
        match header.Submapper with
        | Some 1 -> false
        | Some 2 -> true
        | _ -> header.ChrBanks <= 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let bank = state.PrgBank % numBank32
        cart.PrgRom.[(bank * Bank32 + (int addr - 0x8000)) % cart.PrgRom.Length]

    let writeBnrom (state: State) (cart: Cartridge) (addr: uint16) (value: byte) : State =
        { state with
            PrgBank = int (value &&& cpuRead state cart addr) }

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let bank = state.PrgBank % numBank32
        Array.init 4 (fun r -> (bank * Bank32 + r * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) : int[] =
        let b0 = state.ChrBank0 * Bank4
        let b1 = state.ChrBank1 * Bank4

        [| b0
           b0 + Bank1
           b0 + Bank1 * 2
           b0 + Bank1 * 3
           b1
           b1 + Bank1
           b1 + Bank1 * 2
           b1 + Bank1 * 3 |]


    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        let b0 = state.ChrBank0 * Bank4
        let b1 = state.ChrBank1 * Bank4

        for i in 0..3 do
            buf.[i] <- b0 + i * Bank1
            buf.[i + 4] <- b1 + i * Bank1
