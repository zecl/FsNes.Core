namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper1 =

    type State =
        { ShiftReg: byte
          ShiftCount: int
          Control: byte
          ChrBank0: byte
          ChrBank1: byte
          PrgBank: byte
          IgnoreNextWrite: bool }

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Bank4 = 0x1000

    [<Literal>]
    let private PrgA17 = 0x20000

    let initial: State =
        { ShiftReg = 0uy
          ShiftCount = 0
          Control = 0x0Cuy
          ChrBank0 = 0uy
          ChrBank1 = 0uy
          PrgBank = 0uy
          IgnoreNextWrite = false }

    let write (state: State) (addr: uint16) (value: byte) : State =
        if state.IgnoreNextWrite then
            { state with IgnoreNextWrite = false }
        elif value &&& 0x80uy <> 0uy then
            { state with
                ShiftReg = 0uy
                ShiftCount = 0
                Control = state.Control ||| 0x0Cuy }
        else
            let shifted = (state.ShiftReg >>> 1) ||| ((value &&& 1uy) <<< 4)
            let count = state.ShiftCount + 1

            if count < 5 then
                { state with
                    ShiftReg = shifted
                    ShiftCount = count }
            else
                let s =
                    { state with
                        ShiftReg = 0uy
                        ShiftCount = 0 }

                match (int addr >>> 13) &&& 0x3 with
                | 0 -> { s with Control = shifted }
                | 1 -> { s with ChrBank0 = shifted }
                | 2 -> { s with ChrBank1 = shifted }
                | _ -> { s with PrgBank = shifted }

    let private prgOffset (state: State) (cart: Cartridge) (a: int) : int =
        let prgMode = (int state.Control >>> 2) &&& 0x3
        let numBanks = max 1 (cart.PrgRom.Length / Bank16)
        let outer = if numBanks > 16 then int state.ChrBank0 &&& 0x10 else 0
        let bank = outer ||| (int state.PrgBank &&& 0x0F)
        let last = if numBanks > 16 then outer ||| 0x0F else numBanks - 1

        match prgMode with
        | 0
        | 1 -> (bank &&& 0x1E) * Bank16 + (a - 0x8000)
        | 2 ->
            if a < 0xC000 then
                outer * Bank16 + (a - 0x8000)
            else
                bank * Bank16 + (a - 0xC000)
        | _ ->
            if a < 0xC000 then
                bank * Bank16 + (a - 0x8000)
            else
                last * Bank16 + (a - 0xC000)

    let private prgOffsetA (state: State) (cart: Cartridge) (a: int) : int =
        let offset = prgOffset state cart a

        if state.PrgBank &&& 0x10uy = 0uy then
            offset
        else
            (offset &&& ~~~PrgA17) ||| ((int state.PrgBank &&& 0x08) <<< 14)

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        cart.PrgRom.[prgOffset state cart (int addr) % cart.PrgRom.Length]

    let cpuReadA (state: State) (cart: Cartridge) (addr: uint16) : byte =
        cart.PrgRom.[prgOffsetA state cart (int addr) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> prgOffset state cart (0x8000 + r * 0x2000) % cart.PrgRom.Length)

    let prgBankOffsetsA (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> prgOffsetA state cart (0x8000 + r * 0x2000) % cart.PrgRom.Length)

    let chrWindows (state: State) : struct (int * int) =
        if (int state.Control >>> 4) &&& 1 = 0 then
            let baseOff = (int state.ChrBank0 &&& 0x1E) * Bank4
            struct (baseOff, baseOff + Bank4)
        else
            struct (int state.ChrBank0 * Bank4, int state.ChrBank1 * Bank4)

    let mirror (state: State) : NametableMirror =
        match int state.Control &&& 0x3 with
        | 0 -> SingleScreenLower
        | 1 -> SingleScreenUpper
        | 2 -> Vertical
        | _ -> Horizontal

    let prgRamEnabled (state: State) : bool = int state.PrgBank &&& 0x10 = 0

    let inline isSnrom (cart: Cartridge) (chrRamSize: int) : bool =
        cart.ChrRom.Length = 0
        && chrRamSize = 0x2000
        && cart.PrgRam.Length = 0x2000
        && cart.PrgRom.Length <= 0x40000

    let inline snromA12Matters (state: State) : bool =
        (int state.Control >>> 4) &&& 1 = 1
        && (state.ChrBank0 ^^^ state.ChrBank1) &&& 0x10uy <> 0uy

    let inline snromChrDisablesRam (state: State) (a12: bool) : bool =
        let chr =
            if a12 && (int state.Control >>> 4) &&& 1 = 1 then
                state.ChrBank1
            else
                state.ChrBank0

        chr &&& 0x10uy <> 0uy

    let snromRamEnabled (state: State) (a12: bool) : bool =
        prgRamEnabled state && not (snromChrDisablesRam state a12)

    let prgRamBase (state: State) : int =
        ((int state.ChrBank0 >>> 2) &&& 0x3) * 0x2000
