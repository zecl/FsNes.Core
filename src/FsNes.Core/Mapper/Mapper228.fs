namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper228 =

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr8 = 0x2000

    [<Literal>]
    let private BanksPerChip = 32

    [<Literal>]
    let private MissingChip = 2

    type State =
        { Chip: int
          Page: int
          SameBank: bool
          ChrBank: int
          Mirror: NametableMirror }

    let private latch (addr: int) (value: int) : State =
        { Chip = (addr >>> 11) &&& 0x03
          Page = (addr >>> 6) &&& 0x1F
          SameBank = addr &&& 0x20 <> 0
          ChrBank = ((addr &&& 0x0F) <<< 2) ||| (value &&& 0x03)
          Mirror = if addr &&& 0x2000 <> 0 then Horizontal else Vertical }

    let initial: State = latch 0x8000 0

    let write (_state: State) (addr: uint16) (value: byte) : State = latch (int addr) (int value)

    let private fileChip (chip: int) : int = if chip = 3 then 2 else chip

    let private windowPage (state: State) (upper: bool) : int =
        if state.SameBank then state.Page
        elif upper then state.Page ||| 1
        else state.Page &&& 0x1E

    let private prgOffset (state: State) (cart: Cartridge) (upper: bool) : int =
        let bank = fileChip state.Chip * BanksPerChip + windowPage state upper
        (bank * Bank16) % cart.PrgRom.Length

    let hasPrg (state: State) : bool = state.Chip <> MissingChip

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        if not (hasPrg state) then
            byte (addr >>> 8)
        else
            let a = int addr
            cart.PrgRom.[prgOffset state cart (a >= 0xC000) + (a &&& 0x3FFF)]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> (prgOffset state cart (r >= 2) + (r % 2) * 0x2000) % cart.PrgRom.Length)

    let private chrBase (state: State) (cart: Cartridge) : int =
        (state.ChrBank * Chr8) % max Chr8 cart.ChrRom.Length

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let b = chrBase state cart
        Array.init 8 (fun i -> b + i * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let b = chrBase state cart

        for i in 0..7 do
            buf.[i] <- b + i * 0x400

    let mirrorMode (state: State) : NametableMirror = state.Mirror
