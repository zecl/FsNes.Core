module FsNes.Core.Tests.Unit.Mapper.Mapper88Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// CHR は bit6 の配線が効く 128KB。PRG は 8KB・CHR は 1KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 88
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical // hardwired（header・4screen flag は INes が無視）
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000)) // 各 8KB バンクを番号で埋める
      ChrRom = Array.init chrSize (fun i -> byte (i / 0x400)) // 各 1KB バンクを番号で埋める
      PrgRam = Array.zeroCreate<byte> 8192 }

// $8000=bank select / $8001=bank data を続けて書く
let private selectData (st: MapperState) (cart: Cartridge) (reg: byte) (value: byte) : MapperState =
    let st1 = Mapper.cpuWrite st cart 0x8000us reg
    Mapper.cpuWrite st1 cart 0x8001us value

[<Fact>]
let ``create は mapper 88 で Namco118 を返す`` () =
    Mapper.create (mkCart (128 * 1024) (128 * 1024))
    |> should equal (Some(Namco118 Mapper206.initial))

[<Fact>]
let ``PRG: R6 が $8000 窓・R7 が $A000 窓を選ぶ（206 流用）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        selectData (selectData (Namco118 Mapper206.initial) cart 6uy 3uy) cart 7uy 5uy

    Mapper.cpuRead st cart 0x8000us |> should equal 3uy // R6 → bank 3
    Mapper.cpuRead st cart 0xA000us |> should equal 5uy // R7 → bank 5

[<Fact>]
let ``PRG: $C000 は secondLast 固定・$E000 は last 固定（206 流用）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 16 バンク → last=15 / secondLast=14
    let st = Namco118 Mapper206.initial
    Mapper.cpuRead st cart 0xC000us |> should equal 14uy // secondLast
    Mapper.cpuRead st cart 0xE000us |> should equal 15uy // last

[<Fact>]
let ``CHR: R0/R1(左PT 2KB) は A16=0（bit6 クリア）+ 2KB 整列`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        selectData (selectData (Namco118 Mapper206.initial) cart 0uy 2uy) cart 1uy 4uy

    let offs = Mapper.chrBankOffsets st cart
    offs.Length |> should equal 8
    offs.[0] |> should equal (2 * 0x400)
    offs.[1] |> should equal (3 * 0x400) // R0 の後半 1KB
    offs.[2] |> should equal (4 * 0x400)
    offs.[3] |> should equal (5 * 0x400) // R1 の後半 1KB

[<Fact>]
let ``CHR: R0 の LSB は drop（2KB 整列・206 同型）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = selectData (Namco118 Mapper206.initial) cart 0uy 3uy // bit0 無視 → 2
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (2 * 0x400)
    offs.[1] |> should equal (3 * 0x400)

[<Fact>]
let ``CHR: R0/R1 は bit6 が強制クリア（A16=0＝第1 64KB）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = selectData (Namco118 Mapper206.initial) cart 0uy 0x44uy
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (4 * 0x400) // bit6 落ちて 4
    offs.[1] |> should equal (5 * 0x400)

[<Fact>]
let ``CHR: R2-R5(右PT 1KB) は A16=1（|0x40）＝第2 64KB`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        (Namco118 Mapper206.initial, [ 2uy, 10uy; 3uy, 11uy; 4uy, 12uy; 5uy, 13uy ])
        ||> List.fold (fun s (reg, v) -> selectData s cart reg v)

    let offs = Mapper.chrBankOffsets st cart
    offs.[4] |> should equal ((10 ||| 0x40) * 0x400) // 0x4A
    offs.[5] |> should equal ((11 ||| 0x40) * 0x400)
    offs.[6] |> should equal ((12 ||| 0x40) * 0x400)
    offs.[7] |> should equal ((13 ||| 0x40) * 0x400)

[<Fact>]
let ``CHR: R2 が既に bit6 立ちでも |0x40 で第2 64KB のまま`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    // R2=0x04 → 0x04|0x40=0x44
    let st = selectData (Namco118 Mapper206.initial) cart 2uy 0x04uy
    let offs = Mapper.chrBankOffsets st cart
    offs.[4] |> should equal (0x44 * 0x400)

[<Fact>]
let ``mirror は header 固定（Vertical・4screen flag 無視）・PRG-RAM 無し`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = Namco118 Mapper206.initial
    Mapper.currentMirror st cart |> should equal Vertical
    Mapper.prgRamEnabled st |> should equal false

[<Fact>]
let ``prgBankOffsets は cpuRead と一致する（206 流用）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        selectData (selectData (Namco118 Mapper206.initial) cart 6uy 3uy) cart 7uy 5uy

    let offs = Mapper.prgBankOffsets st cart
    byte (offs.[0] / 0x2000) |> should equal (Mapper.cpuRead st cart 0x8000us)
    byte (offs.[1] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xA000us)
    byte (offs.[2] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xC000us)
    byte (offs.[3] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xE000us)
