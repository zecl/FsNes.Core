module FsNes.Core.Tests.Unit.Mapper.Mapper95Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// mapper 95（NAMCOT-3425）: banking は Mapper206 と同じで、R0 / R1 の bit5 がネームテーブルを選ぶ。
// PRG は 8KB・CHR は 1KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 95
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical // header の値。実際のミラーは SetNtSources で決まる
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000))
      ChrRom = Array.init chrSize (fun i -> byte (i / 0x400))
      PrgRam = Array.zeroCreate<byte> 8192 }

// $8000=bank select / $8001=bank data を続けて書く
let private selectData (st: MapperState) (cart: Cartridge) (reg: byte) (value: byte) : MapperState =
    let st1 = Mapper.cpuWrite st cart 0x8000us reg
    Mapper.cpuWrite st1 cart 0x8001us value

// ntSources を試すために R0 / R1 を直に指定した State
let private stWith (r0: byte) (r1: byte) : Mapper206.State =
    { BankSelect = 0uy
      Banks = [| r0; r1; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |] }

[<Fact>]
let ``create は mapper 95 で Namcot3425 を返す`` () =
    Mapper.create (mkCart (128 * 1024) (32 * 1024))
    |> should equal (Some(Namcot3425 Mapper206.initial))

[<Fact>]
let ``PRG: R6 が $8000 窓・R7 が $A000 窓（206 流用）`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // PRG 128KB = 16 の 8KB バンク

    let st =
        selectData (selectData (Namcot3425 Mapper206.initial) cart 6uy 3uy) cart 7uy 5uy

    Mapper.cpuRead st cart 0x8000us |> should equal 3uy // R6 → bank 3
    Mapper.cpuRead st cart 0xA000us |> should equal 5uy // R7 → bank 5

[<Fact>]
let ``PRG: $C000 secondLast・$E000 last 固定（206 流用）`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // 16 バンク → last=15 / secondLast=14
    let st = Namcot3425 Mapper206.initial
    Mapper.cpuRead st cart 0xC000us |> should equal 14uy
    Mapper.cpuRead st cart 0xE000us |> should equal 15uy

[<Fact>]
let ``CHR: MMC3 mode-0 = R0/R1 が 2KB(LSB drop)・R2-R5 が 1KB（206 流用）`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    let st =
        (Namcot3425 Mapper206.initial, [ 0uy, 2uy; 1uy, 4uy; 2uy, 10uy; 3uy, 11uy; 4uy, 12uy; 5uy, 13uy ])
        ||> List.fold (fun s (reg, v) -> selectData s cart reg v)

    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal 0x0800 // R0=2 → slot0
    offs.[1] |> should equal 0x0C00
    offs.[2] |> should equal 0x1000 // R1=4 → slot2
    offs.[3] |> should equal 0x1400
    offs.[4] |> should equal (10 * 0x400)
    offs.[7] |> should equal (13 * 0x400)

// CIRAM の符号化: bank0 → -1 / bank1 → -2。slot 0,1 は R0 の bit5、slot 2,3 は R1 の bit5

[<Fact>]
let ``ntSources: R0/R1 bit5=0,0 → 全 CIRAM bank0（SingleScreenLower 相当）`` () =
    Mapper95.ntSources (stWith 0x00uy 0x00uy) |> should equal [| -1; -1; -1; -1 |]

[<Fact>]
let ``ntSources: R0/R1 bit5=1,1 → 全 CIRAM bank1（SingleScreenUpper 相当）`` () =
    Mapper95.ntSources (stWith 0x20uy 0x20uy) |> should equal [| -2; -2; -2; -2 |]

[<Fact>]
let ``ntSources: R0 bit5=0 / R1 bit5=1 → (b0,b0,b1,b1)（Horizontal 相当）`` () =
    Mapper95.ntSources (stWith 0x00uy 0x20uy) |> should equal [| -1; -1; -2; -2 |]

[<Fact>]
let ``ntSources: R0 bit5=1 / R1 bit5=0 → (b1,b1,b0,b0)（水平反転・4モード enum 表現不可）`` () =
    Mapper95.ntSources (stWith 0x20uy 0x00uy) |> should equal [| -2; -2; -1; -1 |]

[<Fact>]
let ``ntSources: bit5 以外(bank number)はミラーに影響しない`` () =
    Mapper95.ntSources (stWith 0x1Fuy 0x3Fuy) |> should equal [| -1; -1; -2; -2 |]

[<Fact>]
let ``bit5 二重用途: CHR bank number は bit5 を drop しない`` () =
    let cart = mkCart (128 * 1024) (64 * 1024)
    let st = selectData (Namcot3425 Mapper206.initial) cart 0uy 0x20uy
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (0x20 * 0x400) // bit5 が bank number に含まれる
