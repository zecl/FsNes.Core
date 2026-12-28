module FsNes.Core.Tests.Unit.Mapper.Mapper185Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// CNROM + コピープロテクト（iNES mapper 185）。$8000-$FFFF 全域が単一レジスタ。bit1=CS1、bit0=CS2。
// submapper 4/5/6/7 は CS1/CS2 が 0/1/2/3 のときだけ CHR-ROM が有効。
// submapper 0 は正しい値が分からないので、リセット後の $2007 読みの最初の 2 回だけ読み出しを止める。出典: NESdev CNROM（Mapper 185 の節）。

let private mkCartSub (sub: int option) =
    { Header =
        { Mapper = 185
          PrgBanks = 2
          ChrBanks = 1
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = sub }
      PrgRom = Array.init (32 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (8 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF))
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkCart () = mkCartSub None

[<Theory>]
[<InlineData(4, 0x00, true)>]
[<InlineData(4, 0x20, true)>]
[<InlineData(4, 0x21, false)>]
[<InlineData(5, 0x11, true)>]
[<InlineData(5, 0x21, true)>]
[<InlineData(5, 0x13, false)>]
[<InlineData(6, 0x22, true)>]
[<InlineData(6, 0x2A, true)>]
[<InlineData(6, 0x20, false)>]
[<InlineData(7, 0x33, true)>]
[<InlineData(7, 0x0F, true)>]
[<InlineData(7, 0x00, false)>]
let ``submapper 4-7: 下位 2 bit が submapper-4 のときだけ CHR 有効`` (sub: int) (value: int) (expected: bool) =
    let cart = mkCartSub (Some sub)
    let s = Mapper185.write (Mapper185.create cart) cart (byte value)
    Mapper185.chrProtected s |> should equal (not expected)

[<Fact>]
let ``submapper 4-7: $2007 読みの回数では切り替わらない`` () =
    let cart = mkCartSub (Some 7)
    let s = Mapper185.write (Mapper185.create cart) cart 0x00uy

    let s' =
        s |> Mapper185.ppuDataRead |> Mapper185.ppuDataRead |> Mapper185.ppuDataRead

    Mapper185.chrProtected s' |> should equal true

[<Fact>]
let ``submapper 4: power-on は CS=0 なので CHR 有効、5 は無効`` () =
    Mapper185.chrProtected (Mapper185.create (mkCartSub (Some 4)))
    |> should equal false

    Mapper185.chrProtected (Mapper185.create (mkCartSub (Some 5)))
    |> should equal true

[<Fact>]
let ``submapper 0: リセットのあと $2007 の最初の 2 回だけ読み出しを止め、CHR は切り離さない`` () =
    let s0 = Mapper185.create (mkCart ())
    Mapper185.chrProtected s0 |> should equal false
    Mapper185.ppuDataLocked s0 |> should equal true
    let s1 = Mapper185.ppuDataRead s0
    Mapper185.ppuDataLocked s1 |> should equal true
    let s2 = Mapper185.ppuDataRead s1
    Mapper185.ppuDataLocked s2 |> should equal false
    Mapper185.ppuDataLocked (Mapper185.ppuDataRead s2) |> should equal false
    Mapper185.chrProtected s2 |> should equal false

[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x13)>]
[<InlineData(0x20)>]
[<InlineData(0x33)>]
let ``submapper 0: 書いた値では切り替わらない`` (value: int) =
    let cart = mkCart ()
    let s = Mapper185.write (Mapper185.create cart) cart (byte value)
    Mapper185.chrProtected s |> should equal false
    Mapper185.ppuDataLocked s |> should equal true

    let s' = s |> Mapper185.ppuDataRead |> Mapper185.ppuDataRead

    Mapper185.ppuDataLocked (Mapper185.write s' cart (byte value))
    |> should equal false

[<Fact>]
let ``PRG: 32KB がリニアに固定される（切替レジスタ無し）`` () =
    let cart = mkCart ()
    Mapper185.cpuRead cart 0x8000us |> should equal 0uy
    Mapper185.cpuRead cart 0xE000us |> should equal 3uy

[<Fact>]
let ``PRG: protect の on/off で PRG は動かない`` () =
    let cart = mkCart ()

    Mapper185.prgBankOffsets cart
    |> should equal (Array.init 4 (fun w -> w * 0x2000))

    Mapper185.cpuRead cart 0x8000us |> should equal 0uy

[<Fact>]
let ``CHR: 8KB 単窓を 1KB×8 に割る（1 バンクゆえ常にリニア）`` () =
    let cart = mkCart ()
    let s = Mapper185.write (Mapper185.create cart) cart 0xFFuy

    Mapper185.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``CHR: protect 中でもオフセット自体は据え置き（遮断は PPU 側の役目）`` () =
    let cart = mkCart ()
    let off = Mapper185.chrBankOffsets (Mapper185.create cart) cart
    off |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``Mapper: mapper 185 は CnromProtect として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(CnromProtect _) -> ()
    | other -> failwithf "mapper 185 が CnromProtect に解決されない: %A" other

[<Fact>]
let ``Mapper: chrProtected と ppuDataRead が Mapper185 に委譲される`` () =
    let cart = mkCartSub (Some 7)
    let st = (Mapper.create cart).Value
    Mapper.chrProtected st |> should equal true

    let unlocked =
        (Mapper.create (mkCart ())).Value |> Mapper.ppuDataRead |> Mapper.ppuDataRead

    Mapper.chrProtected unlocked |> should equal false

    Mapper.chrProtected (Mapper.cpuWrite st cart 0x8000us 0x00uy)
    |> should equal true

    Mapper.chrProtected (Mapper.cpuWrite st cart 0x8000us 0x33uy)
    |> should equal false

[<Fact>]
let ``Mapper: 185 以外の chrProtected は常に false`` () =
    let nrom =
        { mkCart () with
            Header = { (mkCart ()).Header with Mapper = 0 } }

    Mapper.chrProtected (Mapper.create nrom).Value |> should equal false

[<Fact>]
let ``Mapper: mirror は header hardwired・PRG-RAM は無い`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.currentMirror st cart |> should equal Horizontal
    Mapper.prgRamEnabled st |> should equal false

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCartSub (Some 7)
    let st = (Mapper.create cart).Value

    Mapper.chrProtected (Mapper.cpuWrite st cart 0xFFFFus 0x00uy)
    |> should equal true
