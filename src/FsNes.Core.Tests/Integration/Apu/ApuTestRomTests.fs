module FsNes.Core.Tests.Integration.Apu.ApuTestRomTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg apu_test の rom_singles（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("1-len_ctr.nes")>]
[<InlineData("2-len_table.nes")>]
[<InlineData("3-irq_flag.nes")>]
[<InlineData("4-jitter.nes")>]
[<InlineData("5-len_timing.nes")>]
[<InlineData("6-irq_flag_timing.nes")>]
[<InlineData("7-dmc_basics.nes")>]
[<InlineData("8-dmc_rates.nes")>]
let ``apu_test が通過する`` (rom: string) =
    let result = BlarggApuRunner.run rom 30_000_000

    Assert.True(
        result.ExitCode = 0,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )
