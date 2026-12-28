module FsNes.Core.Tests.Unit.Mapper.Mapper228Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 書き込みアドレスがレジスタ: A13 ミラー、A12-A11 チップ（2 は open bus）、A10-A6 16KB バンク、A5 バンクサイズ、
// A3-A0 CHR 上位（下位はデータの bit1-0）。ファイルではチップ 3 がチップ 1 の直後（0x100000）に入る。
// 出典: NESdev INES_Mapper_228

let private mkAddr (mirrorH: bool) (chip: int) (page: int) (size16: bool) (chrHi: int) : uint16 =
    let m = if mirrorH then 0x2000 else 0
    let c = (chip &&& 0x03) <<< 11
    let p = (page &&& 0x1F) <<< 6
    let s = if size16 then 0x20 else 0
    let ch = chrHi &&& 0x0F
    uint16 (0x8000 ||| m ||| c ||| p ||| s ||| ch)

let private mkCart () =
    { Header =
        { Mapper = 228
          PrgBanks = 96
          ChrBanks = 64
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (96 * 0x4000) (fun i -> byte (i / 0x4000))
      ChrRom = Array.init (64 * 0x2000) (fun i -> byte (i / 0x2000))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private read (s: Mapper228.State) (addr: uint16) = Mapper228.cpuRead s (mkCart ()) addr

[<Fact>]
let ``create は mapper 228 で Action52 を返す`` () =
    Mapper.create (mkCart ()) |> should equal (Some(Action52 Mapper228.initial))

[<Fact>]
let ``power-on は $8000 に $00 を書いた状態`` () =
    Mapper228.initial
    |> should equal (Mapper228.write Mapper228.initial 0x8000us 0x00uy)

    read Mapper228.initial 0x8000us |> should equal 0uy
    read Mapper228.initial 0xC000us |> should equal 1uy
    Mapper228.mirrorMode Mapper228.initial |> should equal Vertical

[<Theory>]
[<InlineData(0, 0, 0, 1)>]
[<InlineData(0, 5, 4, 5)>]
[<InlineData(1, 0, 32, 33)>]
[<InlineData(3, 0, 64, 65)>]
[<InlineData(3, 31, 94, 95)>]
let ``bit5=0: $8000 は bit0 を落とした bank、$C000 は bit0 を立てた bank`` (chip: int) (page: int) (lo: int) (hi: int) =
    let s = Mapper228.write Mapper228.initial (mkAddr false chip page false 0) 0uy
    read s 0x8000us |> should equal (byte lo)
    read s 0xC000us |> should equal (byte hi)

[<Fact>]
let ``bit5=1: 同じ 16KB を両窓に置く`` () =
    let s = Mapper228.write Mapper228.initial (mkAddr false 0 5 true 0) 0uy
    read s 0x8000us |> should equal 5uy
    read s 0xFFFFus |> should equal 5uy

[<Theory>]
[<InlineData(0x8000)>]
[<InlineData(0xC123)>]
[<InlineData(0xFFFC)>]
let ``チップ 2 は open bus（アドレスの上位バイト）を返す`` (addr: int) =
    let s = Mapper228.write Mapper228.initial (mkAddr false 2 0 false 0) 0uy
    read s (uint16 addr) |> should equal (byte (addr >>> 8))

[<Fact>]
let ``bit13 で H/V ミラー`` () =
    let v = Mapper228.write Mapper228.initial (mkAddr false 0 0 false 0) 0uy
    v.Mirror |> should equal Vertical
    let h = Mapper228.write Mapper228.initial (mkAddr true 0 0 false 0) 0uy
    h.Mirror |> should equal Horizontal

[<Fact>]
let ``CHR = (addr bits3-0)<<2 | (value bits1-0)`` () =
    let s = Mapper228.write Mapper228.initial (mkAddr false 0 0 false 0xA) 0xFFuy
    s.ChrBank |> should equal 43
    let offs = Mapper228.chrBankOffsets s (mkCart ())
    offs.[0] |> should equal (43 * 0x2000)
    offs.[7] |> should equal (43 * 0x2000 + 7 * 0x400)

[<Fact>]
let ``書き込みは前の状態を引き継がない`` () =
    let a = Mapper228.write Mapper228.initial (mkAddr true 3 7 true 0xF) 0x03uy
    Mapper228.write a 0x8000us 0x00uy |> should equal Mapper228.initial

[<Fact>]
let ``prgRamEnabled は false / mirror は State を返す`` () =
    let cart = mkCart ()
    let st = Action52 Mapper228.initial
    Mapper.prgRamEnabled st |> should equal false
    Mapper.currentMirror st cart |> should equal Vertical
    let sH = Mapper228.write Mapper228.initial (mkAddr true 0 0 false 0) 0uy
    Mapper.currentMirror (Action52 sH) cart |> should equal Horizontal
