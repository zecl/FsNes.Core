module FsNes.Core.Tests.Unit.Mapper.Mapper13Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// CPROM(13・Videomation): PRG 32KB 固定 + CHR-RAM 16KB の 4KB バンク切替。
let private mkCart () =
    { Header =
        { Mapper = 13
          PrgBanks = 2 // 32KB
          ChrBanks = 0 // CHR-RAM
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (2 * 0x4000) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号
      ChrRom = Array.zeroCreate<byte> 0 // CHR-RAM
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 13 で Cprom を返す`` () =
    Mapper.create (mkCart ()) |> should equal (Some(Cprom Mapper13.initial))

[<Fact>]
let ``write は bits1-0 を ChrBank に格納（上位ビットは無視）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Cprom Mapper13.initial) cart 0x8000us 0xFEuy
    st |> should equal (Cprom { ChrBank = 2 })

[<Fact>]
let ``chrBankOffsets: slots0-3 は bank0 固定（ChrBank 切替で不変）`` () =
    let cart = mkCart ()

    for bank in 0..3 do
        let st = Mapper.cpuWrite (Cprom Mapper13.initial) cart 0x8000us (byte bank)
        let offs = Mapper.chrBankOffsets st cart
        offs.[0] |> should equal 0
        offs.[1] |> should equal 0x400
        offs.[2] |> should equal 0x800
        offs.[3] |> should equal 0xC00

[<Fact>]
let ``chrBankOffsets: slots4-7 は ChrBank*4KB（bank 0-3 で $0/$1000/$2000/$3000 台）`` () =
    let cart = mkCart ()

    for bank in 0..3 do
        let st = Mapper.cpuWrite (Cprom Mapper13.initial) cart 0x8000us (byte bank)
        let offs = Mapper.chrBankOffsets st cart
        let baseHi = bank * 0x1000
        offs.[4] |> should equal baseHi
        offs.[5] |> should equal (baseHi + 0x400)
        offs.[6] |> should equal (baseHi + 0x800)
        offs.[7] |> should equal (baseHi + 0xC00)

[<Fact>]
let ``PRG は 32KB 固定（NROM 同型・$8000=先頭 / $FFFF=末尾）`` () =
    let cart = mkCart ()
    let st = Cprom Mapper13.initial
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy // 先頭 8KB = bank0
    Mapper.cpuRead st cart 0xFFFFus |> should equal 3uy // 末尾 8KB = bank3

[<Fact>]
let ``mirror は header 固定（Vertical）・PRG-RAM 無し`` () =
    let cart = mkCart ()
    let st = Cprom Mapper13.initial
    Mapper.currentMirror st cart |> should equal Vertical
    Mapper.prgRamEnabled st |> should equal false
