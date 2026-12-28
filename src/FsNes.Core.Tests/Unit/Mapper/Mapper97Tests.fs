module FsNes.Core.Tests.Unit.Mapper.Mapper97Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Irem TAM-S1（mapper 97・快傑ヤンチャ丸）。$8000-$FFFF 全域が 1 本のレジスタ。出典: NESdev INES_Mapper_097
// NESdev はミラーを bit7 の 2 値と書くが、bits7-6 の 4 値を採る。このゲームが書く値では、どちらでも同じになる

/// PRG 256KB（16KB×16・各先頭=バンク番号）+ CHR-RAM。実 ROM と同じ 16 バンク
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x4000)

    for b in 0..15 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 97
          PrgBanks = 16
          ChrBanks = 0 // CHR-RAM
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper97.State) cart =
    Mapper97.cpuRead s cart 0x8000us, Mapper97.cpuRead s cart 0xC000us

[<Fact>]
let ``$8000 は最終バンク固定・$C000 が可変（UxROM と逆）`` () =
    let cart = mkCart ()
    let s = Mapper97.write (Mapper97.initial Horizontal) 0x03uy
    read2 s cart |> should equal (15uy, 3uy)

[<Fact>]
let ``$8000 は可変バンクを変えても動かない`` () =
    let cart = mkCart ()

    for v in [ 0x00uy; 0x05uy; 0x0Fuy ] do
        let s = Mapper97.write (Mapper97.initial Horizontal) v
        fst (read2 s cart) |> should equal 15uy

[<Fact>]
let ``power-on は両窓とも最終バンク`` () =
    let cart = mkCart ()
    read2 (Mapper97.initial Horizontal) cart |> should equal (15uy, 15uy)

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x08, 8)>]
[<InlineData(0x09, 9)>]
[<InlineData(0x0E, 14)>]
[<InlineData(0x0F, 15)>]
let ``PRG バンクは下位4bit`` (value: int) (expected: int) =
    let cart = mkCart ()
    let s = Mapper97.write (Mapper97.initial Horizontal) (byte value)
    snd (read2 s cart) |> should equal (byte expected)

[<Fact>]
let ``PRG: 上位ビット（ミラー用）をバンク番号に巻き込まない`` () =
    let cart = mkCart ()
    let s = Mapper97.write (Mapper97.initial Horizontal) 0x8Euy
    snd (read2 s cart) |> should equal 14uy

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart ()

    for v in [ 0x00uy; 0x89uy; 0x8Euy ] do
        let s = Mapper97.write (Mapper97.initial Horizontal) v
        let offs = Mapper97.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper97.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``power-on の prgBankOffsets も最終バンク（-1 が最終へ解決される）`` () =
    let cart = mkCart ()
    let offs = Mapper97.prgBankOffsets (Mapper97.initial Horizontal) cart
    offs.[0] |> should equal (15 * 0x4000)
    offs.[2] |> should equal (15 * 0x4000)

[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x3F)>]
let ``mirror: bits7-6=00 は 1 画面下位`` (value: int) =
    Mapper97.write (Mapper97.initial Horizontal) (byte value)
    |> Mapper97.mirrorMode
    |> should equal SingleScreenLower

[<Theory>]
[<InlineData(0x40)>]
[<InlineData(0x7F)>]
let ``mirror: bits7-6=01 は Horizontal`` (value: int) =
    Mapper97.write (Mapper97.initial Vertical) (byte value)
    |> Mapper97.mirrorMode
    |> should equal Horizontal

[<Theory>]
[<InlineData(0x80)>]
[<InlineData(0xBF)>]
let ``mirror: bits7-6=10 は Vertical`` (value: int) =
    Mapper97.write (Mapper97.initial Horizontal) (byte value)
    |> Mapper97.mirrorMode
    |> should equal Vertical

[<Theory>]
[<InlineData(0xC0)>]
[<InlineData(0xFF)>]
let ``mirror: bits7-6=11 は 1 画面上位`` (value: int) =
    Mapper97.write (Mapper97.initial Horizontal) (byte value)
    |> Mapper97.mirrorMode
    |> should equal SingleScreenUpper

[<Fact>]
let ``mirror: power-on は header 値（最初の書き込みまで生きる）`` () =
    Mapper97.mirrorMode (Mapper97.initial Horizontal) |> should equal Horizontal
    Mapper97.mirrorMode (Mapper97.initial Vertical) |> should equal Vertical

[<Theory>]
[<InlineData(0x80, 0, "V")>]
[<InlineData(0x88, 8, "V")>]
[<InlineData(0x89, 9, "V")>]
[<InlineData(0x8A, 10, "V")>]
[<InlineData(0x8C, 12, "V")>]
[<InlineData(0x8D, 13, "V")>]
[<InlineData(0x8E, 14, "V")>]
let ``実 ROM が書く 7 種類の値がすべて Vertical + 期待バンクになる`` (value: int) (bank: int) (_mirror: string) =
    // 快傑ヤンチャ丸を 900 フレーム走らせたとき、レジスタに書かれる値はこの 7 種類
    let cart = mkCart ()
    let s = Mapper97.write (Mapper97.initial Horizontal) (byte value)
    Mapper97.mirrorMode s |> should equal Vertical
    snd (read2 s cart) |> should equal (byte bank)

[<Fact>]
let ``Mapper: mapper 97 は IremTamS1 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(IremTamS1 _) -> ()
    | other -> failwithf "mapper 97 が IremTamS1 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / mirror が Mapper97 に委譲される`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x89uy
    Mapper.cpuRead st cart 0xC000us |> should equal 9uy
    Mapper.cpuRead st cart 0x8000us |> should equal 15uy // 固定窓
    Mapper.currentMirror st cart |> should equal Vertical

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x05uy
    Mapper.cpuRead st cart 0xC000us |> should equal 5uy

[<Fact>]
let ``Mapper: CHR は CHR-RAM リニア 8KB（バンク切替なし）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0xFFuy

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart ())).Value |> should equal false
