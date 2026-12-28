module FsNes.Core.Tests.Integration.Apu.ApuResetTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg apu_reset（christopherpow/nes-test-roms）。$6000 = $81 は失敗でなくリセットの要求で、RAM を残すため softReset で応える。
// 4017_timing の合格は 6〜12 サイクル（source/4017_timing.s が 13 以上と 6 未満を落とす）。readme の 9〜12 は実機の典型値。
// 遅延の値は、範囲の中なら実装で変わってよいので固定せず、ExitCode だけを見る。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("4015_cleared.nes")>]
[<InlineData("irq_flag_cleared.nes")>]
[<InlineData("len_ctrs_enabled.nes")>]
[<InlineData("works_immediately.nes")>]
[<InlineData("4017_written.nes")>]
[<InlineData("4017_timing.nes")>]
let ``apu_reset が通過する`` (rom: string) =
    let r = BlarggApuRunner.runReset rom 10_000_000

    Assert.True(r.ExitCode = 0, $"{rom}: exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} msg=[{r.Message}]")
