namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper206 =

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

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

    let chrBankOffsets (state: State) : int[] =
        let b i = int state.Banks.[i]
        let r0 = b 0 &&& 0xFE
        let r1 = b 1 &&& 0xFE

        [| r0; r0 + 1; r1; r1 + 1; b 2; b 3; b 4; b 5 |]
        |> Array.map (fun bank -> bank * Bank1)

    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        let b i = int state.Banks.[i]
        let r0 = b 0 &&& 0xFE
        let r1 = b 1 &&& 0xFE

        buf.[0] <- r0 * Bank1
        buf.[1] <- (r0 + 1) * Bank1
        buf.[2] <- r1 * Bank1
        buf.[3] <- (r1 + 1) * Bank1
        buf.[4] <- b 2 * Bank1
        buf.[5] <- b 3 * Bank1
        buf.[6] <- b 4 * Bank1
        buf.[7] <- b 5 * Bank1
