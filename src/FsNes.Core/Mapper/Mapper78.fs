namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper78 =


    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    type State =
        { PrgBank: int
          ChrBank: int
          Mirror: NametableMirror }

    let initial (mirror: NametableMirror) : State =
        { PrgBank = 0
          ChrBank = 0
          Mirror = mirror }

    let isSingleScreen (header: CartridgeHeader) : bool = header.Submapper = Some 1

    let write (_state: State) (value: byte) : State =
        { PrgBank = int value &&& 0x07
          ChrBank = (int value >>> 4) &&& 0x0F
          Mirror = if int value &&& 0x08 <> 0 then Vertical else Horizontal }

    let writeSingleScreen (state: State) (value: byte) : State =
        { write state value with
            Mirror =
                if int value &&& 0x08 <> 0 then
                    SingleScreenUpper
                else
                    SingleScreenLower }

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

    let mirrorMode (state: State) : NametableMirror = state.Mirror
