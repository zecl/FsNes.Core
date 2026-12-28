module FsNes.Core.Tests.Unit.Mapper.Mapper82Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Taito X1-017（mapper 82）。出典: NESdev INES_Mapper_082

/// PRG 128KB（8KB×16・各先頭=バンク番号）+ CHR 256KB（各 1KB 先頭=番号）。実 ROM と同じ構成
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (256 * 0x400)

    for b in 0..255 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 82
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 32 // 32×8KB=256KB
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0x2000 }

let private w (s: Mapper82.State) addr v = Mapper82.write s (uint16 addr) (byte v)

let private read4 (s: Mapper82.State) cart =
    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ] |> List.map (Mapper82.cpuRead s cart)

/// CHR スロット 8 枚が指す 1KB バンク番号。
let private chrBanks (s: Mapper82.State) cart =
    Mapper82.chrBankOffsets s cart |> Array.map (fun o -> o / 0x400)

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x04, 1)>] // 4 を書いて bank1
[<InlineData(0x08, 2)>]
[<InlineData(0x0C, 3)>]
[<InlineData(0x3C, 15)>]
let ``PRG バンク番号は value を 2bit 右シフトした値`` (value: int) (bank: int) =
    let cart = mkCart ()
    let s = w (Mapper82.initial Horizontal) 0x7EFA value
    (read4 s cart).[0] |> should equal (byte bank)

[<Fact>]
let ``PRG: 下位 2bit は無視される`` () =
    let cart = mkCart ()

    for v in [ 0x04; 0x05; 0x06; 0x07 ] do
        let s = w (Mapper82.initial Horizontal) 0x7EFA v
        (read4 s cart).[0] |> should equal 1uy

[<Fact>]
let ``PRG: $7EFA/$7EFB/$7EFC が $8000/$A000/$C000 に対応し $E000 は最終固定`` () =
    let cart = mkCart ()

    let s =
        w (Mapper82.initial Horizontal) 0x7EFA 0x08 // bank2
        |> fun s -> w s 0x7EFB 0x0C // bank3
        |> fun s -> w s 0x7EFC 0x10 // bank4

    read4 s cart |> should equal [ 2uy; 3uy; 4uy; 15uy ]

[<Fact>]
let ``PRG: power-on は 3 窓とも bank0 + 最終固定`` () =
    let cart = mkCart ()
    read4 (Mapper82.initial Horizontal) cart |> should equal [ 0uy; 0uy; 0uy; 15uy ]

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart ()

    let s = w (Mapper82.initial Horizontal) 0x7EFA 0x14 |> fun s -> w s 0x7EFB 0x08

    let offs = Mapper82.prgBankOffsets s cart

    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
    |> List.iteri (fun i addr -> Mapper82.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``CHR mode0: $0000-$0FFF が 2KB×2 / $1000-$1FFF が 1KB×4`` () =
    let cart = mkCart ()

    let s =
        w (Mapper82.initial Horizontal) 0x7EF0 0x10 // 2KB 窓A → 1KB bank 16,17
        |> fun s -> w s 0x7EF1 0x20 // 2KB 窓B → 18... ではなく 32,33
        |> fun s -> w s 0x7EF2 100
        |> fun s -> w s 0x7EF3 101
        |> fun s -> w s 0x7EF4 102
        |> fun s -> w s 0x7EF5 103

    chrBanks s cart |> should equal [| 16; 17; 32; 33; 100; 101; 102; 103 |]

[<Fact>]
let ``CHR mode1: 2KB 窓と 1KB 窓の位置が入れ替わる（A12 inversion）`` () =
    let cart = mkCart ()

    let s =
        w (Mapper82.initial Horizontal) 0x7EF0 0x10
        |> fun s -> w s 0x7EF1 0x20
        |> fun s -> w s 0x7EF2 100
        |> fun s -> w s 0x7EF3 101
        |> fun s -> w s 0x7EF4 102
        |> fun s -> w s 0x7EF5 103
        |> fun s -> w s 0x7EF6 0x02 // bit1=1 → inversion

    chrBanks s cart |> should equal [| 100; 101; 102; 103; 16; 17; 32; 33 |]

[<Fact>]
let ``CHR 2KB 窓は値の LSB を無視する`` () =
    let cart = mkCart ()
    let even = w (Mapper82.initial Horizontal) 0x7EF0 0x10
    let odd = w (Mapper82.initial Horizontal) 0x7EF0 0x11
    (chrBanks even cart).[0..1] |> should equal [| 16; 17 |]
    (chrBanks odd cart).[0..1] |> should equal [| 16; 17 |] // $11 でも同じ

[<Fact>]
let ``CHR 1KB 窓は LSB を無視しない`` () =
    let cart = mkCart ()
    let s = w (Mapper82.initial Horizontal) 0x7EF2 0x11
    (chrBanks s cart).[4] |> should equal 0x11

[<Fact>]
let ``CHR: mode を往復しても各窓の値は保たれる`` () =
    let cart = mkCart ()

    let s =
        w (Mapper82.initial Horizontal) 0x7EF0 0x10
        |> fun s -> w s 0x7EF2 100
        |> fun s -> w s 0x7EF6 0x02

    let back = w s 0x7EF6 0x00
    (chrBanks back cart).[0] |> should equal 16
    (chrBanks back cart).[4] |> should equal 100

[<Fact>]
let ``mirror: $7EF6 bit0=1 で Vertical・0 で Horizontal`` () =
    let s = Mapper82.initial Horizontal
    Mapper82.mirrorMode (w s 0x7EF6 0x01) |> should equal Vertical
    Mapper82.mirrorMode (w s 0x7EF6 0x00) |> should equal Horizontal

[<Fact>]
let ``mirror: power-on は header 値`` () =
    Mapper82.mirrorMode (Mapper82.initial Vertical) |> should equal Vertical
    Mapper82.mirrorMode (Mapper82.initial Horizontal) |> should equal Horizontal

[<Fact>]
let ``$7EF6 は mirror と A12 inversion を同時に設定する`` () =
    let cart = mkCart ()
    let s = w (Mapper82.initial Horizontal) 0x7EF2 55
    let s2 = w s 0x7EF6 0x03 // bit0=V + bit1=inversion
    Mapper82.mirrorMode s2 |> should equal Vertical
    (chrBanks s2 cart).[0] |> should equal 55 // inversion 側

[<Theory>]
[<InlineData(0x6000, 0)>]
[<InlineData(0x67FF, 0)>]
[<InlineData(0x6800, 1)>]
[<InlineData(0x6FFF, 1)>]
[<InlineData(0x7000, 2)>]
[<InlineData(0x73FF, 2)>]
[<InlineData(0x7400, -1)>] // 範囲外
[<InlineData(0x7EF0, -1)>] // レジスタ帯
[<InlineData(0x7FFF, -1)>]
let ``work RAM の区画判定`` (addr: int) (region: int) =
    Mapper82.ramRegion (uint16 addr) |> should equal region

[<Fact>]
let ``区画ごとに解錠コードが違う`` () =
    let s0 = Mapper82.initial Horizontal

    for r in 0..2 do
        Mapper82.ramUnlocked s0 r |> should equal false

    let s = w s0 0x7EF7 0xCA
    Mapper82.ramUnlocked s 0 |> should equal true
    Mapper82.ramUnlocked s 1 |> should equal false // 区画1 は別コード

    let s = w s 0x7EF8 0x69
    Mapper82.ramUnlocked s 1 |> should equal true

    let s = w s 0x7EF9 0x84
    Mapper82.ramUnlocked s 2 |> should equal true

[<Fact>]
let ``解錠コードが違うと開かない（$CA を区画1 に書いても無効）`` () =
    let s = w (Mapper82.initial Horizontal) 0x7EF8 0xCA
    Mapper82.ramUnlocked s 1 |> should equal false

[<Fact>]
let ``解錠は取り消せる（別の値を書くと再施錠）`` () =
    let s = w (Mapper82.initial Horizontal) 0x7EF7 0xCA
    Mapper82.ramUnlocked s 0 |> should equal true
    let s2 = w s 0x7EF7 0x00
    Mapper82.ramUnlocked s2 0 |> should equal false

[<Fact>]
let ``ramIndex は $6000 起点の連続オフセット`` () =
    Mapper82.ramIndex 0x6000us |> should equal 0
    Mapper82.ramIndex 0x73FFus |> should equal 0x13FF // 5KB の末尾

[<Fact>]
let ``Mapper: mapper 82 は TaitoX1017 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(TaitoX1017 _) -> ()
    | other -> failwithf "mapper 82 が TaitoX1017 に解決されない: %A" other

[<Fact>]
let ``Mapper: 汎用 PRG-RAM 窓は使わない（3 区画は専用の読み書きが処理）`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart ())).Value |> should equal false

[<Fact>]
let ``Mapper: $8000 以降への書き込みでは banking が変わらない`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x8000us 0x3Cuy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 0uy

[<Fact>]
let ``Mapper: banking と mirror が Mapper82 に渡る`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value

    match Mapper.applyTaitoX1005Write st cart 0x7EFAus 0x0Cuy with
    | ValueSome st' ->
        Mapper.cpuRead st' cart 0x8000us |> should equal 3uy

        match Mapper.applyTaitoX1005Write st' cart 0x7EF6us 0x01uy with
        | ValueSome st'' -> Mapper.currentMirror st'' cart |> should equal Vertical
        | ValueNone -> failwith "$7EF6 が seam を通らない"
    | ValueNone -> failwith "82 が $7EF0 帯 seam を通らない"
