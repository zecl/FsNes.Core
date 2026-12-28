namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper76 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr2k = 0x800

    [<Literal>]
    let private Chr1k = 0x400

    type State = { BankSelect: byte; Banks: byte[] }

    let initial: State =
        { BankSelect = 0uy
          Banks = Array.zeroCreate 8 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        if int addr &&& 1 = 0 then
            { state with BankSelect = value }
        else
            let banks = Array.copy state.Banks
            banks.[int (state.BankSelect &&& 0x07uy)] <- value
            { state with Banks = banks }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)
        let region = (int addr - 0x8000) / Bank8

        let bank8 =
            match region with
            | 0 -> int state.Banks.[6] % numBank8
            | 1 -> int state.Banks.[7] % numBank8
            | 2 -> secondLast
            | _ -> last

        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)

        Array.init 4 (fun region ->
            let bank8 =
                match region with
                | 0 -> int state.Banks.[6] % numBank8
                | 1 -> int state.Banks.[7] % numBank8
                | 2 -> secondLast
                | _ -> last

            (bank8 * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        [| for r in 2..5 do
               let bank2k = int state.Banks.[r] % numChr2k
               yield bank2k * Chr2k
               yield bank2k * Chr2k + Chr1k |]


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        for r in 2..5 do
            let bank2k = int state.Banks.[r] % numChr2k
            let slot = (r - 2) * 2
            buf.[slot] <- bank2k * Chr2k
            buf.[slot + 1] <- bank2k * Chr2k + Chr1k
