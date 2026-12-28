module FsNes.Core.Tests.Unit.Mapper.Mapper0Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 指定サイズの PRG-ROM（各バイトに下位アドレスを格納）を持つ Mapper 0 カートリッジ
let private mkCart (prgSize: int) (mirror: NametableMirror) =
    { Header =
        { Mapper = 0
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = 0
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte i)
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``Mapper0 32KB は $8000-$FFFF 全域で PRG を直接読む`` () =
    let cart = mkCart (32 * 1024) Horizontal
    Mapper.cpuRead Nrom cart 0x8000us |> should equal (byte 0x0000)
    Mapper.cpuRead Nrom cart 0xBFFFus |> should equal (byte 0x3FFF)
    Mapper.cpuRead Nrom cart 0xC000us |> should equal (byte 0x4000)
    Mapper.cpuRead Nrom cart 0xFFFFus |> should equal (byte 0x7FFF)

[<Fact>]
let ``Mapper0 16KB は $C000-$FFFF を $8000-$BFFF にミラーする`` () =
    let cart = mkCart (16 * 1024) Horizontal
    Mapper.cpuRead Nrom cart 0x8000us |> should equal (byte 0x0000)
    Mapper.cpuRead Nrom cart 0xC000us |> should equal (byte 0x0000)
    Mapper.cpuRead Nrom cart 0xBFFFus |> should equal (byte 0x3FFF)
    Mapper.cpuRead Nrom cart 0xFFFFus |> should equal (byte 0x3FFF)

[<Fact>]
let ``Mapper0 の PRG 空間への cpuWrite は no-op`` () =
    let cart = mkCart (32 * 1024) Horizontal
    let state' = Mapper.cpuWrite Nrom cart 0x8000us 0x42uy
    state' |> should equal Nrom

[<Fact>]
let ``Mapper0 の currentMirror はヘッダのミラーを返す`` () =
    Mapper.currentMirror Nrom (mkCart (16 * 1024) Vertical) |> should equal Vertical

    Mapper.currentMirror Nrom (mkCart (16 * 1024) Horizontal)
    |> should equal Horizontal

[<Fact>]
let ``Mapper create は mapper 0 で Nrom を返す`` () =
    Mapper.create (mkCart (16 * 1024) Horizontal) |> should equal (Some Nrom)

[<Fact>]
let ``Mapper create は未実装 mapper で None を返す`` () =
    let cart =
        { mkCart (16 * 1024) Horizontal with
            Header =
                { (mkCart (16 * 1024) Horizontal).Header with
                    Mapper = 99 } }

    Mapper.create cart |> should equal None
