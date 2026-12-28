module FsNes.Core.Tests.Unit.Mapper.BandaiFcg153Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Bandai mapper 153（ファミコンジャンプII）。LZ93D50 に $6000-$7FFF の 8KB SRAM と CHR-RAM を足したもの。
// 出典: NESdev INES_Mapper_153。本文は SRAM の enable を bit4 と書くが、bit5 を採る

/// PRG 512KB（16KB×32・各先頭=バンク番号）+ CHR-RAM。実 ROM と同じ構成
let private mkCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x4000)

    for b in 0..31 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 153
          PrgBanks = 32
          ChrBanks = 0 // CHR-RAM
          Mirror = Vertical
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.empty
      PrgRam = Array.create 8192 0xFFuy }

/// $x000-$x007 の 8 本に同じ bit0 を書く。
let private writeOuter (state: BandaiFcg.State) (bit0: int) =
    [ 0..7 ]
    |> List.fold (fun s i -> BandaiFcg.write s (uint16 (0x8000 + i)) (byte bit0)) state

[<Fact>]
let ``153: outer=0 のとき inner bank がそのまま $8000 に出る`` () =
    let cart = mkCart ()
    let s = BandaiFcg.write BandaiFcg.initial153 0x8008us 5uy
    BandaiFcg.cpuRead s cart 0x8000us |> should equal 5uy

[<Fact>]
let ``153: $x000-$x003 の bit0 が outer bank(+16) になる`` () =
    let cart = mkCart ()

    let s =
        BandaiFcg.write BandaiFcg.initial153 0x8008us 5uy // inner=5
        |> fun s -> writeOuter s 1 // outer=1 → bank 5+16=21

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 21uy

[<Fact>]
let ``153: outer は $x000-$x003 のうち 1 本でも bit0 が立てば有効`` () =
    let cart = mkCart ()

    let s =
        BandaiFcg.write BandaiFcg.initial153 0x8008us 0uy
        |> fun s -> BandaiFcg.write s 0x8003us 1uy // 1 本だけ bit0

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 16uy

[<Theory>]
[<InlineData(0x8004)>]
[<InlineData(0x8005)>]
[<InlineData(0x8006)>]
[<InlineData(0x8007)>]
let ``153: $x004-$x007 の bit0 は outer に効かない`` (addr: int) =
    let cart = mkCart ()

    let s =
        BandaiFcg.write BandaiFcg.initial153 0x8008us 5uy
        |> fun s -> BandaiFcg.write s (uint16 addr) 1uy

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 5uy

[<Fact>]
let ``153: bit0 以外は outer に影響しない`` () =
    let cart = mkCart ()

    let s =
        BandaiFcg.write BandaiFcg.initial153 0x8008us 3uy |> fun s -> writeOuter s 0xFE // bit0 = 0（他ビットは全部立てる）

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 3uy

[<Fact>]
let ``153: $C000 の固定窓は ROM 最終バンクでなく 0x0F ||| outer`` () =
    let cart = mkCart ()
    let lo = BandaiFcg.initial153 // outer=0
    BandaiFcg.cpuRead lo cart 0xC000us |> should equal 15uy

    let hi = writeOuter BandaiFcg.initial153 1 // outer=1
    BandaiFcg.cpuRead hi cart 0xC000us |> should equal 31uy

[<Fact>]
let ``153: prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart ()

    let s = BandaiFcg.write BandaiFcg.initial153 0x8008us 2uy |> fun s -> writeOuter s 1

    let offs = BandaiFcg.prgBankOffsets s cart

    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
    |> List.iteri (fun i addr -> BandaiFcg.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``153: CHR はリニア 8KB（$x000-$x007 は CHR バンクでない）`` () =
    let cart = mkCart ()
    let s = writeOuter BandaiFcg.initial153 1

    BandaiFcg.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``153: $x00D bit5 が $6000-$7FFF SRAM の enable`` () =
    BandaiFcg.write BandaiFcg.initial153 0x800Dus 0x00uy
    |> BandaiFcg.prgRamEnabled
    |> should equal false

    BandaiFcg.write BandaiFcg.initial153 0x800Dus 0x20uy
    |> BandaiFcg.prgRamEnabled
    |> should equal true

[<Fact>]
let ``153: power-on は SRAM 有効`` () =
    // 電源投入時の値は資料に無い。実 ROM が起動するのは有効のときだけなので、有効とする
    BandaiFcg.prgRamEnabled BandaiFcg.initial153 |> should equal true

[<Fact>]
let ``sub5(LZ93D50) は outer bank を持たない（$x000-$x007 は CHR バンクのまま）`` () =
    let cart = mkCart ()

    let s =
        BandaiFcg.write BandaiFcg.initial 0x8008us 5uy
        |> fun s -> [ 0..7 ] |> List.fold (fun s i -> BandaiFcg.write s (uint16 (0x8000 + i)) 1uy) s

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 5uy // outer が効いていない
    BandaiFcg.cpuRead s cart 0xC000us |> should equal 31uy // 固定窓は ROM 最終バンクのまま

[<Fact>]
let ``sub5/sub4 は PrgRam を持たない（$x00D は EEPROM 側の担当）`` () =
    BandaiFcg.prgRamEnabled BandaiFcg.initial |> should equal false
    BandaiFcg.prgRamEnabled BandaiFcg.initialFcg12 |> should equal false

    BandaiFcg.write BandaiFcg.initial 0x800Dus 0x20uy
    |> BandaiFcg.prgRamEnabled
    |> should equal false

[<Fact>]
let ``Mapper: mapper 153 は Bandai(Lz93d50Sram) として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(Bandai(s, _, _)) -> s.Variant |> should equal BandaiFcg.Lz93d50Sram
    | other -> failwithf "mapper 153 が Bandai に解決されない: %A" other

[<Fact>]
let ``Mapper: 153 は prgRamEnabled=true（$6000-$7FFF battery SRAM）`` () =
    let st = (Mapper.create (mkCart ())).Value
    Mapper.prgRamEnabled st |> should equal true

[<Fact>]
let ``Mapper: 153 の mirror レジスタ($x009)は sub5 と同じ 4 モード`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st = Mapper.cpuWrite st cart 0x8009us 1uy
    Mapper.currentMirror st cart |> should equal Horizontal
