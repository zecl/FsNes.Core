namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper86 =

    [<Literal>]
    let private Bank32 = 0x8000

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State = { PrgBank: int; ChrBank: int }

    let initial: State = { PrgBank = 0; ChrBank = 0 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0x7000 with
        | 0x6000 ->
            let v = int value

            { PrgBank = (v &&& 0x30) >>> 4
              ChrBank = (v &&& 0x03) ||| ((v >>> 4) &&& 0x04) }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let bank32 = state.PrgBank % numBank32
        cart.PrgRom.[(bank32 * Bank32 + (int addr &&& 0x7FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let baseOff = (state.PrgBank % numBank32) * Bank32
        Array.init 4 (fun w -> (baseOff + w * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numChr8k = max 1 (cart.ChrRom.Length / Bank8)
        let baseOff = (state.ChrBank % numChr8k) * Bank8
        Array.init 8 (fun i -> baseOff + i * Chr1k)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr8k = max 1 (cart.ChrRom.Length / Bank8)
        let baseOff = (state.ChrBank % numChr8k) * Bank8

        for i in 0..7 do
            buf.[i] <- baseOff + i * Chr1k
