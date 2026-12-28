namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper77 =

    type State = { PrgBank: int; ChrBank: int }

    [<Literal>]
    let private Prg32 = 0x8000

    [<Literal>]
    let private Chr2 = 0x800

    [<Literal>]
    let CartRamSize = 0x2000

    let initial: State = { PrgBank = 0; ChrBank = 0 }

    let write (_state: State) (value: byte) : State =
        { PrgBank = int value &&& 0x0F
          ChrBank = (int value >>> 4) &&& 0x0F }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Prg32)
        cart.PrgRom.[((state.PrgBank % numBanks) * Prg32 + (int addr - 0x8000)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Prg32)
        Array.init 4 (fun r -> ((state.PrgBank % numBanks) * Prg32 + r * 0x2000) % cart.PrgRom.Length)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let romLen = cart.ChrRom.Length
        let numBanks = max 1 (romLen / Chr2)
        let bank = (state.ChrBank % numBanks) * Chr2
        buf.[0] <- bank
        buf.[1] <- bank + 0x400

        for s in 2..7 do
            buf.[s] <- romLen + (s - 2) * 0x400

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let buf = Array.zeroCreate 8
        chrBankOffsetsInto buf state cart
        buf

    let ntSources (cart: Cartridge) : int[] =
        let ramNt = cart.ChrRom.Length + 0x1800
        [| -1; -2; ramNt; ramNt + 0x400 |]
