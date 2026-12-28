module FsNes.Core.Tests.Unit.Mapper.Mapper70Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Bandai 74*161/32。mapper 70 は [PPPP CCCC]、mapper 152 は [MPPP CCCC]（M=1 画面ミラーの A / B）。
// 出典: NESdev INES_Mapper_070 / INES_Mapper_152

/// PRG 128KB（16KB×8・各先頭=バンク番号）+ CHR 128KB（各 1KB 先頭=番号）。実 ROM と同じ構成
let private mkCart mapper =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    let chr = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        chr.[b * 0x2000] <- byte b

    { Header =
        { Mapper = mapper
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper70.State) cart =
    Mapper70.cpuRead s cart 0x8000us, Mapper70.cpuRead s cart 0xC000us

let private chrBankOf (s: Mapper70.State) cart =
    (Mapper70.chrBankOffsets s cart).[0] / 0x2000

[<Fact>]
let ``$8000 が可変・$C000 は最終バンク固定（UxROM 同型）`` () =
    let cart = mkCart 70
    let s = Mapper70.write (Mapper70.initial Mapper70.Hardwired) 0x30uy // PRG bank3
    read2 s cart |> should equal (3uy, 7uy)

[<Fact>]
let ``power-on は PRG bank0 + 最終固定`` () =
    let cart = mkCart 70
    read2 (Mapper70.initial Mapper70.Hardwired) cart |> should equal (0uy, 7uy)

[<Theory>]
[<InlineData(0x00, 0, 0)>]
[<InlineData(0x4F, 4, 15)>] // ポケットザウルスが書く値
[<InlineData(0x2F, 2, 15)>] // ポケットザウルスが書く値
[<InlineData(0x10, 1, 0)>] // アルカノイドII が書く値
[<InlineData(0x40, 4, 0)>] // 鬼太郎2 が書く値
let ``レジスタ decode: bits7-4=PRG / bits3-0=CHR`` (value: int) (prg: int) (chr: int) =
    let cart = mkCart 70
    let s = Mapper70.write (Mapper70.initial Mapper70.Hardwired) (byte value)
    fst (read2 s cart) |> should equal (byte prg)
    chrBankOf s cart |> should equal chr

[<Fact>]
let ``CHR: 8KB 単窓が 1KB×8 の連続スロットへ展開される`` () =
    let cart = mkCart 70
    let s = Mapper70.write (Mapper70.initial Mapper70.Hardwired) 0x05uy

    Mapper70.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> 5 * 0x2000 + i * 0x400))

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart 70

    for v in [ 0x00uy; 0x30uy; 0xC0uy ] do
        let s = Mapper70.write (Mapper70.initial Mapper70.Hardwired) v
        let offs = Mapper70.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper70.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``mapper 70: ミラーは基板 hardwired（bit7 を書いても変わらない）`` () =
    let s0 = Mapper70.initial Mapper70.Hardwired
    Mapper70.mirrorMode s0 Horizontal |> should equal Horizontal

    let s1 = Mapper70.write s0 0x80uy // bit7=1
    Mapper70.mirrorMode s1 Horizontal |> should equal Horizontal
    Mapper70.mirrorMode s1 Vertical |> should equal Vertical

[<Fact>]
let ``mapper 152: bit7 で 1 画面ミラー A/B を選ぶ（起動時から 1 画面）`` () =
    let s0 = Mapper70.initial Mapper70.MirrorControl
    Mapper70.mirrorMode s0 Horizontal |> should equal SingleScreenLower

    let sB = Mapper70.write s0 0x80uy
    Mapper70.mirrorMode sB Horizontal |> should equal SingleScreenUpper

    let sA = Mapper70.write sB 0x00uy
    Mapper70.mirrorMode sA Horizontal |> should equal SingleScreenLower

[<Fact>]
let ``mapper 152: header のミラーは無視される`` () =
    let s = Mapper70.initial Mapper70.MirrorControl
    Mapper70.mirrorMode s Horizontal |> should equal SingleScreenLower
    Mapper70.mirrorMode s Vertical |> should equal SingleScreenLower

[<Fact>]
let ``PRG bit 幅の差（70=4bit / 152=3bit）は 8 バンク ROM では結果が同じ`` () =
    let cart = mkCart 70

    for v in [ 0x80uy; 0x90uy; 0xC0uy; 0xF0uy ] do
        let h = Mapper70.write (Mapper70.initial Mapper70.Hardwired) v
        let m = Mapper70.write (Mapper70.initial Mapper70.MirrorControl) v
        fst (read2 h cart) |> should equal (fst (read2 m cart))

[<Fact>]
let ``Mapper: mapper 70 は Bandai74161(Hardwired) として生成される`` () =
    match Mapper.create (mkCart 70) with
    | Some(Bandai74161 s) -> s.Variant |> should equal Mapper70.Hardwired
    | other -> failwithf "mapper 70 が解決されない: %A" other

[<Fact>]
let ``Mapper: mapper 152 は Bandai74161(MirrorControl) として生成される`` () =
    match Mapper.create (mkCart 152) with
    | Some(Bandai74161 s) -> s.Variant |> should equal Mapper70.MirrorControl
    | other -> failwithf "mapper 152 が解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / CHR / mirror が Mapper70 に委譲される`` () =
    let cart = mkCart 70
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x35uy
    Mapper.cpuRead st cart 0x8000us |> should equal 3uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy
    (Mapper.chrBankOffsets st cart).[0] |> should equal (5 * 0x2000)
    Mapper.currentMirror st cart |> should equal Horizontal

[<Fact>]
let ``Mapper: 152 の mirror がディスパッチ経由でも 1 画面になる`` () =
    let cart = mkCart 152
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x80uy
    Mapper.currentMirror st cart |> should equal SingleScreenUpper

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart 70
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x20uy
    Mapper.cpuRead st cart 0x8000us |> should equal 2uy

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart 70)).Value |> should equal false
