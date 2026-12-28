namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper28 =

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    [<Literal>]
    let ChrRamSize = 0x8000

    type State =
        { Select: int
          ChrBank: int
          Inner: int
          Mode: int
          Outer: int }

    let initial: State =
        { Select = 0
          ChrBank = 0
          Inner = 0
          Mode = 0
          Outer = 0xFF }

    let select (state: State) (value: byte) : State =
        { state with
            Select = int value &&& 0x81 }

    let private oneScreen (mode: int) (value: int) : int =
        if mode &&& 0x02 = 0 then
            (mode &&& 0x3E) ||| ((value >>> 4) &&& 0x01)
        else
            mode

    let write (state: State) (value: byte) : State =
        let v = int value

        match state.Select with
        | 0x00 ->
            { state with
                ChrBank = v &&& 0x03
                Mode = oneScreen state.Mode v }
        | 0x01 ->
            { state with
                Inner = v &&& 0x0F
                Mode = oneScreen state.Mode v }
        | 0x80 -> { state with Mode = v &&& 0x3F }
        | _ -> { state with Outer = v }

    let private bank16 (state: State) (upper: bool) : int =
        let half = if upper then 1 else 0
        let size = (state.Mode >>> 4) &&& 0x03
        let prgMode = (state.Mode >>> 2) &&& 0x03

        if prgMode < 2 then
            let mask = (1 <<< size) - 1
            (((state.Outer &&& ~~~mask) ||| (state.Inner &&& mask)) <<< 1) ||| half
        elif half = prgMode - 2 then
            (state.Outer <<< 1) ||| half
        else
            let mask = (2 <<< size) - 1
            ((state.Outer <<< 1) &&& ~~~mask) ||| (state.Inner &&& mask)

    let private prgOffset (state: State) (cart: Cartridge) (upper: bool) : int =
        (bank16 state upper * Bank16) % cart.PrgRom.Length

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let a = int addr
        cart.PrgRom.[prgOffset state cart (a >= 0xC000) + (a &&& 0x3FFF)]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> prgOffset state cart (r >= 2) + (r % 2) * 0x2000)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let size =
            if cart.ChrRom.Length = 0 then
                ChrRamSize
            else
                cart.ChrRom.Length

        let start = (state.ChrBank * Chr8) % size

        for i in 0..7 do
            buf.[i] <- start + i * 0x400

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let buf = Array.zeroCreate<int> 8
        chrBankOffsetsInto buf state cart
        buf

    let mirrorMode (state: State) : NametableMirror =
        match state.Mode &&& 0x03 with
        | 0 -> SingleScreenLower
        | 1 -> SingleScreenUpper
        | 2 -> Vertical
        | _ -> Horizontal
