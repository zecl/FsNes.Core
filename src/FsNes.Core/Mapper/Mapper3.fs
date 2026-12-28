namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper3 =

    type State = { ChrBank: int }

    [<Literal>]
    let private Chr8 = 0x2000

    let initial: State = { ChrBank = 0 }

    let write (state: State) (value: byte) : State = { state with ChrBank = int value }

    let cpuRead (cart: Cartridge) (addr: uint16) : byte = Mapper0.cpuRead cart addr

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks
        Array.init 8 (fun i -> bank * Chr8 + i * 0x400)


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400

    let prgBankOffsets (cart: Cartridge) : int[] = Mapper0.prgBankOffsets cart
