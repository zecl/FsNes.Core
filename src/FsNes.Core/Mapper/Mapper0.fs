namespace FsNes.Core.Mapper

open FsNes.Core
open FsNes.Core.Cartridge

module Mapper0 =

    let isNrom368 (cart: Cartridge) : bool = cart.PrgRom.Length = 0xC000

    let private upperStart (cart: Cartridge) : int = if isNrom368 cart then 0x4000 else 0

    let cpuRead (cart: Cartridge) (addr: uint16) : byte =
        let at = upperStart cart + int (addr - 0x8000us)
        FastArray.itemUnchecked (at % cart.PrgRom.Length) cart.PrgRom

    let lowRead (cart: Cartridge) (addr: uint16) : byte voption =
        if isNrom368 cart && addr >= 0x4800us then
            ValueSome cart.PrgRom.[int addr - 0x4000]
        else
            ValueNone

    let prgBankOffsets (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> (upperStart cart + r * 0x2000) % cart.PrgRom.Length)
