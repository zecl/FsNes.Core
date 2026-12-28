module FsNes.Core.Tests.Integration.Mapper.Mmc3IrqTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg mmc3_irq_tests（christopherpow/nes-test-roms）。合格は画面の "PASSED"。
// 5 と 6 は MMC3 の別の版を見るので、1 つの版では片方しか通らない（readme）。5 は HeaderOverride が submapper 4 にする。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("1.Clocking.nes")>]
[<InlineData("2.Details.nes")>]
[<InlineData("3.A12_clocking.nes")>]
[<InlineData("4.Scanline_timing.nes")>]
[<InlineData("5.MMC3_rev_A.nes")>]
[<InlineData("6.MMC3_rev_B.nes")>]
let ``mmc3_irq_tests が通過する`` (rom: string) =
    let result =
        BlarggConsoleRunner.run (BlarggConsoleRunner.mmc3IrqRomPath rom) 10_000_000

    Assert.True(
        result.Passed,
        $"{rom}: passed={result.Passed} timedout={result.TimedOut} steps={result.Steps}\nscreen=\n{result.Screen}"
    )
