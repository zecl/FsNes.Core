module FsNes.Core.Tests.Integration.Cpu.BlarggCpuTest5Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: christopherpow/nes-test-roms blargg_nes_cpu_test5
// 画面の最後が、通過なら All tests complete、落ちたら Errors: n と Failed になる。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("cpu.nes")>]
[<InlineData("official.nes")>]
let ``blargg_nes_cpu_test5 が通過する`` (rom: string) =
    let result =
        BlarggConsoleRunner.runUntilHaltScreen (TestRomPaths.romPath "blargg_nes_cpu_test5" rom) 60_000_000

    let screen = result.Screen.TrimEnd()

    Assert.True(
        not result.TimedOut
        && screen.EndsWith "All tests complete"
        && not (screen.Contains "Failed"),
        $"{rom}: timedout={result.TimedOut} steps={result.Steps} screen=\n{screen}"
    )
