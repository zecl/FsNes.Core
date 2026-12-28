module FsNes.Core.Tests.Unit.Mapper.Mapper71Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// PRG（各バイト=下位アドレス）・CHR は CHR-RAM 前提で空。
let private mkCart (prgSize: int) =
    { Header =
        { Mapper = 71
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = 0
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte i)
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 71 で Camerica を返す`` () =
    Mapper.create (mkCart (128 * 1024))
    |> should equal (Some(Camerica Mapper71.initial))

[<Fact>]
let ``cpuWrite: $C000-$FFFF のみバンク採用（$8000-$BFFF は無視）`` () =
    let cart = mkCart (128 * 1024)

    Mapper.cpuWrite (Camerica Mapper71.initial) cart 0xC000us 3uy
    |> should equal (Camerica { PrgBank = 3 })
    // $8000-$BFFF は Fire Hawk のミラー制御なので、バンクにしない
    Mapper.cpuWrite (Camerica { PrgBank = 2 }) cart 0x9000us 7uy
    |> should equal (Camerica { PrgBank = 2 })

[<Fact>]
let ``cpuRead: $8000-$BFFF=可変バンク / $C000-$FFFF=最終バンク固定`` () =
    let cart = mkCart (128 * 1024) // 8×16KB
    let st = Camerica { PrgBank = 2 }
    Mapper.cpuRead st cart 0x8000us |> should equal 0x00uy
    Mapper.cpuRead st cart 0x8001us |> should equal 0x01uy
    Mapper.cpuRead st cart 0xC000us |> should equal 0x00uy
    Mapper.cpuRead (Camerica { PrgBank = 5 }) cart 0xC000us |> should equal 0x00uy

[<Fact>]
let ``バンクは %正規化（過大選択でも範囲内）`` () =
    let cart = mkCart (64 * 1024) // 4×16KB

    Mapper.cpuRead (Camerica { PrgBank = 6 }) cart 0x8000us // 6%4=2
    |> should equal (Mapper.cpuRead (Camerica { PrgBank = 2 }) cart 0x8000us)

[<Fact>]
let ``chrBankOffsets は CHR-RAM リニア 8KB`` () =
    let cart = mkCart (64 * 1024)

    Mapper.chrBankOffsets (Camerica Mapper71.initial) cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``prgRamEnabled は false・mirror はヘッダ固定`` () =
    let cart = mkCart (64 * 1024)
    Mapper.prgRamEnabled (Camerica Mapper71.initial) |> should equal false
    Mapper.currentMirror (Camerica Mapper71.initial) cart |> should equal Vertical
