module FsNes.Core.Tests.Unit.Mapper.Mapper34Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// NINA-001(34・Impossible Mission II): PRG 32KB bank + CHR 4KB×2 bank + PRG-RAM 8KB。
let private mkCart () =
    { Header =
        { Mapper = 34
          PrgBanks = 4 // 64KB
          ChrBanks = 8 // 64KB CHR-ROM
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (4 * 0x4000) (fun i -> byte (i / 0x8000)) // 各 32KB バンク=番号(0,1)
      ChrRom = Array.init (8 * 0x2000) (fun i -> byte (i / 0x1000)) // 各 4KB バンク=番号(0-15)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 34 で Nina001 を返す`` () =
    Mapper.create (mkCart ()) |> should equal (Some(Nina001 Mapper34.initial))

[<Fact>]
let ``write: $7FFD=PRG / $7FFE=CHR0 / $7FFF=CHR1 を decode`` () =
    let s1 = Mapper34.write Mapper34.initial 0x7FFDus 1uy
    s1.PrgBank |> should equal 1
    let s2 = Mapper34.write s1 0x7FFEus 0x0Auy
    s2.ChrBank0 |> should equal 0x0A
    let s3 = Mapper34.write s2 0x7FFFus 0x0Fuy
    s3.ChrBank1 |> should equal 0x0F

[<Fact>]
let ``write: CHR bank は下位4bit（bits7-4 無視）`` () =
    let s = Mapper34.write Mapper34.initial 0x7FFEus 0xFAuy // &0x0F = 0x0A
    s.ChrBank0 |> should equal 0x0A

[<Fact>]
let ``write: $7FFC 以下は State 不変（レジスタ非該当）`` () =
    Mapper34.write Mapper34.initial 0x7FFCus 0xFFuy |> should equal Mapper34.initial

[<Fact>]
let ``cpuRead: PRG 32KB bank（$8000-$FFFF 全域が同一 bank）`` () =
    let cart = mkCart ()
    let s1 = Mapper34.write Mapper34.initial 0x7FFDus 1uy // bank1
    Mapper34.cpuRead s1 cart 0x8000us |> should equal 1uy
    Mapper34.cpuRead s1 cart 0xFFFFus |> should equal 1uy
    let s0 = Mapper34.write Mapper34.initial 0x7FFDus 0uy // bank0
    Mapper34.cpuRead s0 cart 0x8000us |> should equal 0uy

[<Fact>]
let ``chrBankOffsets: slots0-3=ChrBank0*4KB / slots4-7=ChrBank1*4KB`` () =
    let s =
        { Mapper34.initial with
            ChrBank0 = 2
            ChrBank1 = 5 }

    let offs = Mapper34.chrBankOffsets s
    offs.Length |> should equal 8
    offs.[0] |> should equal 0x2000 // ChrBank0=2 → 0x2000
    offs.[1] |> should equal 0x2400
    offs.[3] |> should equal 0x2C00
    offs.[4] |> should equal 0x5000 // ChrBank1=5 → 0x5000
    offs.[5] |> should equal 0x5400
    offs.[7] |> should equal 0x5C00

[<Fact>]
let ``mirror は header 固定（Vertical）・PRG-RAM 有り`` () =
    let cart = mkCart ()
    let st = Nina001 Mapper34.initial
    Mapper.currentMirror st cart |> should equal Vertical
    Mapper.prgRamEnabled st |> should equal true

let private bnromCart () =
    let cart = mkCart ()

    { cart with
        Header = { cart.Header with ChrBanks = 0 }
        PrgRom =
            Array.init 0x20000 (fun i ->
                if i % 0x8000 = 0x10 then
                    0xFEuy
                else
                    byte (i / 0x8000) ||| 0xF0uy)
        ChrRom = Array.zeroCreate 0x2000 }

[<Theory>]
[<InlineData(0, 8, false)>]
[<InlineData(0, 2, false)>]
[<InlineData(0, 1, true)>]
[<InlineData(0, 0, true)>]
[<InlineData(1, 0, false)>]
[<InlineData(2, 8, true)>]
let ``submapper で BNROM を見分け、無ければ CHR が 8 KB 以下かで決める`` (sub: int, chrBanks: int, bnrom: bool) =
    let cart = mkCart ()

    let header =
        { cart.Header with
            ChrBanks = chrBanks
            Submapper = if sub = 0 then None else Some sub }

    let expected =
        if bnrom then
            Bnrom Mapper34.initial
        else
            Nina001 Mapper34.initial

    Mapper.create { cart with Header = header } |> should equal (Some expected)

[<Fact>]
let ``BNROM は書いた値と ROM の AND で 32 KB を選ぶ`` () =
    let cart = bnromCart ()
    let start = Mapper.create cart |> Option.get
    let third = Mapper.cpuWrite start cart 0x8010us 0x03uy
    Mapper.cpuRead third cart 0x8000us |> should equal 0xF2uy
    Mapper.cpuRead third cart 0xFFFFus |> should equal 0xF2uy

    Mapper.prgMap third cart
    |> should equal [| 0x10000; 0x12000; 0x14000; 0x16000 |]

[<Fact>]
let ``BNROM は RAM の有無をカートリッジの PRG RAM の大きさに任せ、ミラーはヘッダのまま`` () =
    let cart = bnromCart ()
    let state = Mapper.create cart |> Option.get
    Mapper.prgRamEnabled state |> should equal true
    Mapper.currentMirror state cart |> should equal Vertical
