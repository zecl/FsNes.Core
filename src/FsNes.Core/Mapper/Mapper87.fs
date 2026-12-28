namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper87 =

    [<Literal>]
    let private Chr8 = 0x2000

    type State = { ChrBank: int }

    let initial: State = { ChrBank = 0 }

    let write (_state: State) (value: byte) : State =
        { ChrBank = ((int value &&& 0x01) <<< 1) ||| ((int value &&& 0x02) >>> 1) }

    let cpuRead (cart: Cartridge) (addr: uint16) : byte = Mapper0.cpuRead cart addr

    let prgBankOffsets (cart: Cartridge) : int[] = Mapper0.prgBankOffsets cart

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks
        Array.init 8 (fun i -> bank * Chr8 + i * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400
