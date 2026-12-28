module FsNes.Core.Tests.Unit.Mapper.Mapper232Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// Camerica BF9096(232・Quattro): outer block(bits4-3) + inner page(bits1-0)。PRG 256KB。
let private mkCart () =
    { Header =
        { Mapper = 232
          PrgBanks = 16 // 256KB
          ChrBanks = 0 // CHR-RAM
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (16 * 0x4000) (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号(0-15)
      ChrRom = Array.zeroCreate<byte> 0 // CHR-RAM
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 232 で Bf9096 を返す`` () =
    Mapper.create (mkCart ()) |> should equal (Some(Bf9096 Mapper232.initial))

[<Fact>]
let ``write: $8000-$BFFF=outer block(bits4-3) / $C000-$FFFF=inner page(bits1-0)`` () =
    let s1 = Mapper232.write Mapper232.initial 0x8000us 0x18uy
    s1.Block |> should equal 3
    let s2 = Mapper232.write s1 0xC000us 0x02uy
    s2.Page |> should equal 2

[<Fact>]
let ``write: block は bits4-3 のみ / page は bits1-0 のみ`` () =
    let s1 = Mapper232.write Mapper232.initial 0x8000us 0xFFuy // (0xFF>>3)&3 = 3
    s1.Block |> should equal 3
    let s2 = Mapper232.write Mapper232.initial 0xC000us 0xFFuy // 0xFF&3 = 3
    s2.Page |> should equal 3

[<Fact>]
let ``cpuRead: 可変窓=(block<<2)|page / 固定窓=(block<<2)|3`` () =
    let cart = mkCart ()
    let s: Mapper232.State = { Block = 2; Page = 1 }
    Mapper232.cpuRead s cart 0x8000us |> should equal 9uy // 可変窓 (2<<2)|1
    Mapper232.cpuRead s cart 0xC000us |> should equal 11uy // 固定窓 (2<<2)|3

[<Fact>]
let ``cpuRead: 固定窓は block 内 page3（block 切替で追従）`` () =
    let cart = mkCart ()
    let s0: Mapper232.State = { Block = 0; Page = 0 }
    Mapper232.cpuRead s0 cart 0xC000us |> should equal 3uy // (0<<2)|3
    let s3: Mapper232.State = { Block = 3; Page = 0 }
    Mapper232.cpuRead s3 cart 0xC000us |> should equal 15uy // (3<<2)|3

[<Fact>]
let ``mirror は header 固定（Vertical）・PRG-RAM 無し`` () =
    let cart = mkCart ()
    let st = Bf9096 Mapper232.initial
    Mapper.currentMirror st cart |> should equal Vertical
    Mapper.prgRamEnabled st |> should equal false
