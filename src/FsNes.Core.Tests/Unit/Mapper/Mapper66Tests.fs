module FsNes.Core.Tests.Unit.Mapper.Mapper66Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// PRG（各バイト=下位アドレス）＋ CHR を持つ Mapper 66 カートリッジ。
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 66
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte i)
      ChrRom = Array.init chrSize (fun i -> byte i)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 66 で Gxrom を返す`` () =
    Mapper.create (mkCart (128 * 1024) (32 * 1024))
    |> should equal (Some(Gxrom Mapper66.initial))

[<Fact>]
let ``cpuWrite: 上位2bit=PRG / 下位2bit=CHR`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    Mapper.cpuWrite (Gxrom Mapper66.initial) cart 0x8000us 0x23uy
    |> should equal (Gxrom { PrgBank = 2; ChrBank = 3 })

    Mapper.cpuWrite (Gxrom Mapper66.initial) cart 0xFFFFus 0x31uy
    |> should equal (Gxrom { PrgBank = 3; ChrBank = 1 })

[<Fact>]
let ``cpuRead: 選択した 32KB バンクを読む`` () =
    let cart = mkCart (128 * 1024) (8 * 1024) // PRG 128KB = 4 バンク(32KB)
    let st = Gxrom { PrgBank = 1; ChrBank = 0 }
    Mapper.cpuRead st cart 0x8000us |> should equal 0x00uy // offset 0x8000
    Mapper.cpuRead st cart 0x8001us |> should equal 0x01uy // offset 0x8001

    Mapper.cpuRead (Gxrom { PrgBank = 0; ChrBank = 0 }) cart 0x8000us
    |> should equal 0x00uy

[<Fact>]
let ``chrBankOffsets: 選択した 8KB バンクを 1KB×8 に展開`` () =
    let cart = mkCart (32 * 1024) (32 * 1024) // CHR 32KB = 4 バンク
    let offs = Mapper.chrBankOffsets (Gxrom { PrgBank = 0; ChrBank = 3 }) cart
    offs.[0] |> should equal 0x6000 // 3*0x2000
    offs.[7] |> should equal (0x6000 + 7 * 0x400)

[<Fact>]
let ``バンクは %正規化（過大選択でも範囲内）`` () =
    let cart = mkCart (64 * 1024) (16 * 1024) // PRG 2 バンク・CHR 2 バンク
    let a = Mapper.cpuRead (Gxrom { PrgBank = 3; ChrBank = 0 }) cart 0x8000us
    let b = Mapper.cpuRead (Gxrom { PrgBank = 1; ChrBank = 0 }) cart 0x8000us
    a |> should equal b

    Mapper.chrBankOffsets (Gxrom { PrgBank = 0; ChrBank = 3 }) cart
    |> should equal (Mapper.chrBankOffsets (Gxrom { PrgBank = 0; ChrBank = 1 }) cart)

[<Fact>]
let ``prgRamEnabled は false・mirror はヘッダ固定`` () =
    let cart = mkCart (64 * 1024) (8 * 1024)
    Mapper.prgRamEnabled (Gxrom Mapper66.initial) |> should equal false
    Mapper.currentMirror (Gxrom Mapper66.initial) cart |> should equal Vertical
