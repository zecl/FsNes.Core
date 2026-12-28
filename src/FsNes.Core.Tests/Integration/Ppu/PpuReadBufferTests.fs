module FsNes.Core.Tests.Integration.Ppu.PpuReadBufferTests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggPpuRunner

// 出典: blargg ppu_read_buffer（christopherpow/nes-test-roms）。$2007 の読み出しバッファの 79 項目。
// PRG-RAM が無いので $6000 は使えず、タイル番号も ASCII でないので、画面に描かれた "Passed" の絵で判定する。
// 画面のハッシュは、実装にバグがあっても一致し続けるので使わない。

/// ROM の CHR にある "Passed" の 6 文字
let private passedGlyphs =
    [ [ "######.."
        "##...##."
        "##...##."
        "######.."
        "##......"
        "##......"
        "##......"
        "........" ] // P
      [ "........"
        "........"
        ".####..."
        "....##.."
        ".#####.."
        "##..##.."
        ".###.##."
        "........" ] // a
      [ "........"
        "........"
        ".####..."
        "##......"
        ".####..."
        "....##.."
        "#####..."
        "........" ] // s
      [ "........"
        "........"
        ".####..."
        "##......"
        ".####..."
        "....##.."
        "#####..."
        "........" ] // s
      [ "........"
        "........"
        ".####..."
        "##..##.."
        "######.."
        "##......"
        ".####..."
        "........" ] // e
      [ "....##.."
        "....##.."
        ".#####.."
        "##..##.."
        "##..##.."
        "##..##.."
        ".#####.."
        "........" ] ] // d
    |> List.map GlyphScreen.ofArt

[<Fact; Trait("Category", "Rom")>]
let ``ppu_read_buffer が通過する`` () =
    let path = ppuReadBufferRomPath ()
    let m, steps, hangDetected = runUntilHangMachine path 25_000_000
    let bus = NesMachine.ppuBus m
    let ppu = NesMachine.ppu m

    let bgBase = if ppu.Ctrl &&& 0x10uy <> 0uy then 0x1000us else 0x0000us

    let glyphOf (tile: byte) =
        Array.init 8 (fun y -> bus.Read(bgBase + uint16 tile * 16us + uint16 y))

    let tiles =
        Array.init 30 (fun row -> Array.init 32 (fun col -> bus.Read(0x2000us + uint16 (row * 32 + col))))

    let found = GlyphScreen.findGlyphRun tiles glyphOf passedGlyphs

    let diag () =
        $"hangDetected={hangDetected} steps={steps} ctrl={ppu.Ctrl:X2}\n{GlyphScreen.renderScreen (tiles, glyphOf)}"

    Assert.True(hangDetected, $"ROM が完了しなかった（自己ループ未検出）\n{diag ()}")
    Assert.True(found.IsSome, $"画面に \"Passed\" が描かれていない\n{diag ()}")
