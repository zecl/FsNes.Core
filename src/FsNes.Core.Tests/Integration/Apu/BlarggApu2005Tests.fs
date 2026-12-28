module FsNes.Core.Tests.Integration.Apu.BlarggApu2005Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg_apu_2005.07.30。画面に結果の番号が出て、$01 が通過（同梱の tests.txt）。08.irq_timing は CpuInterruptsTests で見る。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("01.len_ctr.nes")>]
[<InlineData("02.len_table.nes")>]
[<InlineData("03.irq_flag.nes")>]
[<InlineData("04.clock_jitter.nes")>]
[<InlineData("05.len_timing_mode0.nes")>]
[<InlineData("06.len_timing_mode1.nes")>]
[<InlineData("07.irq_flag_timing.nes")>]
[<InlineData("09.reset_timing.nes")>]
[<InlineData("10.len_halt_timing.nes")>]
[<InlineData("11.len_reload_timing.nes")>]
let ``blargg_apu_2005 が通過する（result code $01）`` (rom: string) =
    let result =
        BlarggConsoleRunner.runUntilHaltScreen (TestRomPaths.romPath "blargg_apu_2005" rom) 8_000_000

    Assert.True(
        result.Screen.Contains("$01"),
        $"{rom}: timedout={result.TimedOut} steps={result.Steps} screen=[{result.Screen.Trim()}]"
    )
