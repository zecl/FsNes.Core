namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper89 =

    type State =
        { PrgBank: int
          ChrBank: int
          ScreenB: bool }

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    let initial: State =
        { PrgBank = 0
          ChrBank = 0
          ScreenB = false }

    let write (_state: State) (value: byte) : State =
        let v = int value

        { PrgBank = (v >>> 4) &&& 0x07
          ChrBank = ((v >>> 4) &&& 0x08) ||| (v &&& 0x07)
          ScreenB = v &&& 0x08 <> 0 }

    let private bankOf (state: State) (numBanks: int) (a: int) =
        if a < 0xC000 then
            state.PrgBank % numBanks
        else
            numBanks - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr
        cart.PrgRom.[(bankOf state numBanks a * Bank16 + (a &&& 0x3FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)

        Array.init 4 (fun r ->
            (bankOf state numBanks (0x8000 + r * 0x2000) * Bank16 + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = state.ChrBank % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let buf = Array.zeroCreate 8
        chrBankOffsetsInto buf state cart
        buf

    let mirror (state: State) : NametableMirror =
        if state.ScreenB then
            SingleScreenUpper
        else
            SingleScreenLower
