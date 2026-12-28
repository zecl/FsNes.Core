module FsNes.Core.Tests.Unit.Mapper.Mapper3Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// PRG（各バイト=下位アドレス）＋ CHR（サイズ指定）を持つ Mapper 3 カートリッジ。
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 3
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
let ``create は mapper 3 で Cnrom を返す`` () =
    Mapper.create (mkCart (32 * 1024) (32 * 1024))
    |> should equal (Some(Cnrom Mapper3.initial))

[<Fact>]
let ``PRG は固定（NROM 同型）: 32KB は直読み`` () =
    let cart = mkCart (32 * 1024) (8 * 1024)
    let st = Cnrom Mapper3.initial
    Mapper.cpuRead st cart 0x8000us |> should equal (byte 0x00)
    Mapper.cpuRead st cart 0xFFFFus |> should equal 0xFFuy // PRG offset 0x7FFF = byte 32767 = 0xFF
    let st' = Mapper.cpuWrite st cart 0x8000us 3uy
    Mapper.cpuRead st' cart 0x8000us |> should equal (byte 0x00)

[<Fact>]
let ``cpuWrite は全域で CHR バンクレジスタ（addr 不問）`` () =
    let cart = mkCart (16 * 1024) (32 * 1024)

    Mapper.cpuWrite (Cnrom Mapper3.initial) cart 0x8000us 2uy
    |> should equal (Cnrom { ChrBank = 2 })

    Mapper.cpuWrite (Cnrom Mapper3.initial) cart 0xEEEEus 1uy
    |> should equal (Cnrom { ChrBank = 1 })

[<Fact>]
let ``chrBankOffsets: 選択した 8KB バンクを 1KB×8 に展開`` () =
    let cart = mkCart (16 * 1024) (32 * 1024) // CHR 32KB = 4 バンク
    let offs = Mapper.chrBankOffsets (Cnrom { ChrBank = 2 }) cart
    offs.Length |> should equal 8
    offs.[0] |> should equal 0x4000 // 2*0x2000
    offs.[7] |> should equal (0x4000 + 7 * 0x400) // 0x5C00

[<Fact>]
let ``chrBankOffsets: 過大バンクは %正規化（4 バンクで bank6→bank2）`` () =
    let cart = mkCart (16 * 1024) (32 * 1024)
    let a = Mapper.chrBankOffsets (Cnrom { ChrBank = 6 }) cart
    let b = Mapper.chrBankOffsets (Cnrom { ChrBank = 2 }) cart
    a |> should equal b

[<Fact>]
let ``prgRamEnabled は false・mirror はヘッダ固定`` () =
    let cart = mkCart (16 * 1024) (8 * 1024)
    Mapper.prgRamEnabled (Cnrom Mapper3.initial) |> should equal false
    Mapper.currentMirror (Cnrom Mapper3.initial) cart |> should equal Horizontal
