module FsNes.Core.Tests.Unit.Mapper.Mapper11Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 11
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte i)
      ChrRom = Array.init chrSize (fun i -> byte i)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 11 で Colordreams を返す`` () =
    Mapper.create (mkCart (128 * 1024) (64 * 1024))
    |> should equal (Some(Colordreams Mapper11.initial))

[<Fact>]
let ``cpuWrite: 下位2bit=PRG / 上位4bit=CHR（GxROM と逆）`` () =
    let cart = mkCart (128 * 1024) (64 * 1024)

    Mapper.cpuWrite (Colordreams Mapper11.initial) cart 0x8000us 0x13uy
    |> should equal (Colordreams { PrgBank = 3; ChrBank = 1 })

    Mapper.cpuWrite (Colordreams Mapper11.initial) cart 0xFFFFus 0x31uy
    |> should equal (Colordreams { PrgBank = 1; ChrBank = 3 })

[<Fact>]
let ``cpuRead: 選択した 32KB バンク`` () =
    let cart = mkCart (128 * 1024) (8 * 1024) // 4×32KB
    let st = Colordreams { PrgBank = 1; ChrBank = 0 }
    Mapper.cpuRead st cart 0x8000us |> should equal 0x00uy // offset 0x8000
    Mapper.cpuRead st cart 0x8001us |> should equal 0x01uy

[<Fact>]
let ``chrBankOffsets: 選択した 8KB バンクを 1KB×8 に展開`` () =
    let cart = mkCart (32 * 1024) (64 * 1024) // CHR 64KB = 8 バンク
    let offs = Mapper.chrBankOffsets (Colordreams { PrgBank = 0; ChrBank = 5 }) cart
    offs.[0] |> should equal (5 * 0x2000)
    offs.[7] |> should equal (5 * 0x2000 + 7 * 0x400)

[<Fact>]
let ``バンクは %正規化（過大選択でも範囲内）`` () =
    let cart = mkCart (64 * 1024) (16 * 1024) // PRG 2×32KB・CHR 2×8KB

    Mapper.cpuRead (Colordreams { PrgBank = 3; ChrBank = 0 }) cart 0x8000us
    |> should equal (Mapper.cpuRead (Colordreams { PrgBank = 1; ChrBank = 0 }) cart 0x8000us)

    Mapper.chrBankOffsets (Colordreams { PrgBank = 0; ChrBank = 5 }) cart
    |> should equal (Mapper.chrBankOffsets (Colordreams { PrgBank = 0; ChrBank = 1 }) cart)

[<Fact>]
let ``prgRamEnabled は false・mirror はヘッダ固定`` () =
    let cart = mkCart (64 * 1024) (8 * 1024)
    Mapper.prgRamEnabled (Colordreams Mapper11.initial) |> should equal false

    Mapper.currentMirror (Colordreams Mapper11.initial) cart
    |> should equal Horizontal
