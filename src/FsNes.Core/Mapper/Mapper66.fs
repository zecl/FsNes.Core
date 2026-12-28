namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper66 =

    type State = { PrgBank: int; ChrBank: int }

    [<Literal>]
    let private Prg32 = 0x8000

    [<Literal>]
    let private Chr8 = 0x2000

    let initial: State = { PrgBank = 0; ChrBank = 0 }

    let write (state: State) (value: byte) : State =
        { PrgBank = (int value &&& 0x30) >>> 4
          ChrBank = int value &&& 0x03 }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Prg32)
        let bank = ((state.PrgBank % numBanks) + numBanks) % numBanks
        cart.PrgRom.[(bank * Prg32 + (int addr - 0x8000)) % cart.PrgRom.Length]

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks
        Array.init 8 (fun i -> bank * Chr8 + i * 0x400)


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Prg32)
        let bank = ((state.PrgBank % numBanks) + numBanks) % numBanks
        Array.init 4 (fun r -> (bank * Prg32 + r * 0x2000) % cart.PrgRom.Length)
