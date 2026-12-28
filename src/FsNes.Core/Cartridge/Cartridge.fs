namespace FsNes.Core.Cartridge

open FsNes.Core.Ppu

type CartridgeHeader =
    { Mapper: int
      PrgBanks: int
      ChrBanks: int
      Mirror: NametableMirror
      HasBattery: bool
      HasTrainer: bool
      Submapper: int option }

[<NoComparison; NoEquality>]
type Cartridge =
    { Header: CartridgeHeader
      PrgRom: byte[]
      ChrRom: byte[]
      PrgRam: byte[] }
