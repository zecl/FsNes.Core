namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper70 =


    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    type Variant =
        | Hardwired
        | MirrorControl

    type State =
        { PrgBank: int
          ChrBank: int
          ScreenB: bool
          Variant: Variant }

    let initial (variant: Variant) : State =
        { PrgBank = 0
          ChrBank = 0
          ScreenB = false
          Variant = variant }

    let write (state: State) (value: byte) : State =
        let prgMask =
            match state.Variant with
            | Hardwired -> 0x0F
            | MirrorControl -> 0x07

        { state with
            PrgBank = (int value >>> 4) &&& prgMask
            ChrBank = int value &&& 0x0F
            ScreenB = value &&& 0x80uy <> 0uy }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.PrgBank % numBanks) * Bank16 + (a - 0x8000)
            else
                (numBanks - 1) * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)

        Array.init 4 (fun r ->
            let bankBase =
                if r < 2 then
                    (state.PrgBank % numBanks) * Bank16
                else
                    (numBanks - 1) * Bank16

            (bankBase + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks
        Array.init 8 (fun i -> bank * Chr8 + i * 0x400)


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400

    let mirrorMode (state: State) (headerMirror: NametableMirror) : NametableMirror =
        match state.Variant with
        | Hardwired -> headerMirror
        | MirrorControl ->
            if state.ScreenB then
                SingleScreenUpper
            else
                SingleScreenLower
