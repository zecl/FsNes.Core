module FsNes.Core.Tests.Integration.Ppu.BlarggPpu2005Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg_ppu_tests_2005.09.15b（christopherpow/nes-test-roms）。画面に結果の番号が出て、$01 が通過（readme）。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("palette_ram.nes")>]
[<InlineData("power_up_palette.nes")>]
[<InlineData("sprite_ram.nes")>]
[<InlineData("vbl_clear_time.nes")>]
[<InlineData("vram_access.nes")>]
let ``blargg_ppu_tests_2005 が通過する（result code $01）`` (rom: string) =
    let result =
        BlarggConsoleRunner.runUntilHaltScreen (BlarggConsoleRunner.blarggPpu2005RomPath rom) 8_000_000

    Assert.True(
        result.Screen.Contains("$01"),
        $"{rom}: timedout={result.TimedOut} steps={result.Steps} screen=\n{result.Screen}"
    )
