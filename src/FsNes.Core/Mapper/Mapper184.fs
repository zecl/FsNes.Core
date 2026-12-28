namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper184 =

    [<Literal>]
    let private Chr4 = 0x1000

    [<Literal>]
    let private Chr1k = 0x400

    type State = { ChrLo: int; ChrHi: int }

    let private decode (value: byte) : State =
        { ChrLo = int value &&& 0x07
          ChrHi = 0x04 ||| ((int value >>> 4) &&& 0x03) }

    let initial: State = decode 0uy

    let write (_state: State) (value: byte) : State = decode value

    let cpuRead (cart: Cartridge) (addr: uint16) : byte = Mapper0.cpuRead cart addr

    let prgBankOffsets (cart: Cartridge) : int[] = Mapper0.prgBankOffsets cart

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr4)
        let lo = (state.ChrLo % numBanks) * Chr4
        let hi = (state.ChrHi % numBanks) * Chr4
        Array.init 8 (fun i -> (if i < 4 then lo else hi) + (i % 4) * Chr1k)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr4)
        let lo = (state.ChrLo % numBanks) * Chr4
        let hi = (state.ChrHi % numBanks) * Chr4

        for i in 0..3 do
            buf.[i] <- lo + i * Chr1k
            buf.[i + 4] <- hi + i * Chr1k
