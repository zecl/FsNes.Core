namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper72 =


    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    type State =
        { PrgBank: int
          ChrBank: int
          PrgFlag: bool
          ChrFlag: bool }

    let initial: State =
        { PrgBank = 0
          ChrBank = 0
          PrgFlag = false
          ChrFlag = false }

    let private writeWith (prgMask: int) (state: State) (value: byte) : State =
        let v = int value
        let bit7 = (v &&& 0x80) <> 0
        let bit6 = (v &&& 0x40) <> 0

        { PrgBank =
            if not state.PrgFlag && bit7 then
                v &&& prgMask
            else
                state.PrgBank
          ChrBank =
            if not state.ChrFlag && bit6 then
                v &&& 0x0F
            else
                state.ChrBank
          PrgFlag = bit7
          ChrFlag = bit6 }

    let write (state: State) (value: byte) : State = writeWith 0x07 state value

    let writeJf19 (state: State) (value: byte) : State = writeWith 0x0F state value

    let cpuReadJf19 (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                a - 0x8000
            else
                (state.PrgBank % numBanks) * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsetsJf19 (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)

        Array.init 4 (fun r ->
            let bankBase = if r < 2 then 0 else (state.PrgBank % numBanks) * Bank16
            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBanks - 1
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.PrgBank % numBanks) * Bank16 + (a - 0x8000)
            else
                last * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let last = numBanks - 1

        Array.init 4 (fun r ->
            let bankBase =
                if r < 2 then
                    (state.PrgBank % numBanks) * Bank16
                else
                    last * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = state.ChrBank % numBanks
        Array.init 8 (fun i -> (bank * Chr8 + i * 0x400) % cart.ChrRom.Length)


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = state.ChrBank % numBanks

        for i in 0..7 do
            buf.[i] <- (bank * Chr8 + i * 0x400) % cart.ChrRom.Length
