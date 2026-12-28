namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper210 =

    type Variant =
        | Namco175
        | Namco340

    type State =
        { Variant: Variant
          Chr: byte[]
          Prg: byte[]
          Mirror: NametableMirror
          RamEnabled: bool }

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    let initial (variant: Variant) (mirror: NametableMirror) : State =
        { Variant = variant
          Chr = Array.zeroCreate 8
          Prg = Array.zeroCreate 3
          Mirror = mirror
          RamEnabled = false }

    let private mirrorOf (value: byte) : NametableMirror =
        match int value >>> 6 with
        | 0 -> SingleScreenLower
        | 1 -> Vertical
        | 2 -> SingleScreenUpper
        | _ -> Horizontal

    let private setPrg (state: State) (i: int) (value: byte) =
        let prg = Array.copy state.Prg
        prg.[i] <- value &&& 0x3Fuy
        prg

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF800 with
        | a when a < 0xC000 ->
            let chr = Array.copy state.Chr
            chr.[(a - 0x8000) >>> 11] <- value
            { state with Chr = chr }
        | 0xC000 when state.Variant = Namco175 ->
            { state with
                RamEnabled = value &&& 1uy <> 0uy }
        | 0xE000 ->
            { state with
                Prg = setPrg state 0 value
                Mirror =
                    (if state.Variant = Namco340 then
                         mirrorOf value
                     else
                         state.Mirror) }
        | 0xE800 ->
            { state with
                Prg = setPrg state 1 value }
        | 0xF000 ->
            { state with
                Prg = setPrg state 2 value }
        | _ -> state

    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        if region < 3 then
            int state.Prg.[region] % numBank8
        else
            numBank8 - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let bank8 = prgBank8 state numBank8 ((int addr - 0x8000) / Bank8)
        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        Array.init 4 (fun region -> (prgBank8 state numBank8 region * Bank8) % cart.PrgRom.Length)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        for i in 0..7 do
            buf.[i] <- (int state.Chr.[i] % numChr1k) * Chr1k

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let buf = Array.zeroCreate 8
        chrBankOffsetsInto buf state cart
        buf

    let prgRamEnabled (state: State) : bool = state.RamEnabled
