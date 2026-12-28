module FsNes.Core.Tests.Unit.Mapper.Mapper184Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Sunsoft-1（mapper 184）。$6000-$7FFF 全域が 1 本のレジスタ [.1HH .LLL]。出典: NESdev INES_Mapper_184

/// PRG 32KB（各 8KB 先頭=バンク番号）+ CHR 32KB（各 1KB 先頭=番号）。
/// 実 ROM の CHR 16KB では bank 4-7 が 0-3 に折り返して bit6 を見分けられないので、8 バンクにする
let private mkCart () =
    let prg = Array.zeroCreate<byte> (4 * 0x2000) // 32KB

    for b in 0..3 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (32 * 0x400) // 32KB = 8×4KB

    for b in 0..31 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 184
          PrgBanks = 2 // 2×16KB=32KB
          ChrBanks = 4 // 4×8KB=32KB
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

/// 下位窓 / 上位窓が指している 4KB バンク番号（スロット0 と スロット4 の 1KB マーカーから逆算）。
let private windowsOf (s: Mapper184.State) cart =
    let offs = Mapper184.chrBankOffsets s cart
    offs.[0] / 0x1000, offs.[4] / 0x1000

[<Theory>]
[<InlineData(0x00, 0, 4)>] // 全 0 でも上位窓は bank4（bit6 がハード固定）
[<InlineData(0x05, 5, 4)>] // LLL=5
[<InlineData(0x07, 7, 4)>] // LLL は 0-7 全域
[<InlineData(0x40, 0, 4)>] // bit6 を立てても上位窓は 4（HH=00）
[<InlineData(0x50, 0, 5)>] // HH=01 → 5
[<InlineData(0x60, 0, 6)>] // HH=10 → 6
[<InlineData(0x70, 0, 7)>] // HH=11 → 7
[<InlineData(0x73, 3, 7)>] // 両窓同時
let ``レジスタ decode: LLL=下位窓 / 1HH=上位窓`` (value: int) (expLo: int) (expHi: int) =
    let cart = mkCart ()
    let s = Mapper184.write Mapper184.initial (byte value)
    windowsOf s cart |> should equal (expLo, expHi)

[<Fact>]
let ``上位窓は常に bank 4-7（bit6 はハードで 1）`` () =
    let cart = mkCart ()

    for v in 0..255 do
        let _, hi = windowsOf (Mapper184.write Mapper184.initial (byte v)) cart
        hi |> should be (greaterThanOrEqualTo 4)
        hi |> should be (lessThanOrEqualTo 7)

[<Fact>]
let ``bit3 と bit7 は無視される`` () =
    let cart = mkCart ()
    windowsOf (Mapper184.write Mapper184.initial 0x08uy) cart |> should equal (0, 4)
    windowsOf (Mapper184.write Mapper184.initial 0x80uy) cart |> should equal (0, 4)
    windowsOf (Mapper184.write Mapper184.initial 0xFFuy) cart |> should equal (7, 7)

[<Fact>]
let ``power-on は下位=0 / 上位=4（レジスタ 0 を decode に通した状態）`` () =
    let cart = mkCart ()
    windowsOf Mapper184.initial cart |> should equal (0, 4)

[<Fact>]
let ``直前の値は残らない（レジスタは毎回上書き）`` () =
    let cart = mkCart ()

    let s =
        Mapper184.write Mapper184.initial 0x73uy |> fun s -> Mapper184.write s 0x00uy

    windowsOf s cart |> should equal (0, 4)

[<Fact>]
let ``CHR: 4KB×2 窓がそれぞれ 1KB×4 の連続スロットへ展開される`` () =
    let cart = mkCart ()
    let s = Mapper184.write Mapper184.initial 0x62uy // 下位=2 / 上位=6

    Mapper184.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> (if i < 4 then 2 else 6) * 0x1000 + (i % 4) * 0x400))

[<Fact>]
let ``CHR: バンク数が足りない ROM では % 正規化される（アトランチスの謎は 4 バンク）`` () =
    let cart = mkCart ()

    let small =
        { cart with
            ChrRom = Array.sub cart.ChrRom 0 (16 * 0x400) } // 16KB=4 バンク

    windowsOf (Mapper184.write Mapper184.initial 0x00uy) small
    |> should equal (0, 0) // bank4 % 4

    windowsOf (Mapper184.write Mapper184.initial 0x70uy) small
    |> should equal (0, 3) // bank7 % 4

[<Fact>]
let ``PRG: 32KB がリニアに固定される（切替レジスタ無し）`` () =
    let cart = mkCart ()
    Mapper184.cpuRead cart 0x8000us |> should equal 0uy
    Mapper184.cpuRead cart 0xA000us |> should equal 1uy
    Mapper184.cpuRead cart 0xC000us |> should equal 2uy
    Mapper184.cpuRead cart 0xE000us |> should equal 3uy

[<Fact>]
let ``PRG: CHR を切り替えても PRG は動かない`` () =
    let cart = mkCart ()
    let s = Mapper184.write Mapper184.initial 0x77uy

    Mapper184.prgBankOffsets cart
    |> should equal (Array.init 4 (fun w -> w * 0x2000))

    Mapper184.cpuRead cart 0x8000us |> should equal 0uy
    windowsOf s cart |> should equal (7, 7) // CHR 側は確かに動いている

[<Fact>]
let ``Mapper: mapper 184 は Sunsoft1 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(Sunsoft1 _) -> ()
    | other -> failwithf "mapper 184 が Sunsoft1 に解決されない: %A" other

[<Fact>]
let ``Mapper: mirror は header hardwired（制御レジスタ無し）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.currentMirror st cart |> should equal Vertical

[<Fact>]
let ``Mapper: work RAM は持たない（レジスタ帯が $6000-$7FFF を占有）`` () =
    let st = (Mapper.create (mkCart ())).Value
    Mapper.prgRamEnabled st |> should equal false

[<Fact>]
let ``Mapper: $8000 以降への書き込みでは banking が変わらない`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x8000us 0x77uy

    match st2 with
    | Sunsoft1 s -> windowsOf s cart |> should equal (0, 4)
    | other -> failwithf "case が変わった: %A" other

[<Fact>]
let ``Mapper: $6000 帯の読み書きが Mapper184 に渡る`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value

    match Mapper.applyRegBand6000Write st 0x6000us 0x62uy with
    | ValueSome st' ->
        (Mapper.chrBankOffsets st' cart).[0] |> should equal (2 * 0x1000)
        (Mapper.chrBankOffsets st' cart).[4] |> should equal (6 * 0x1000)
    | ValueNone -> failwith "184 が $6000 帯 seam を通らない"
