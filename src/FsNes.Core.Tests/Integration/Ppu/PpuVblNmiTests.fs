module FsNes.Core.Tests.Integration.Ppu.PpuVblNmiTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg ppu_vbl_nmi（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("01-vbl_basics.nes")>]
[<InlineData("02-vbl_set_time.nes")>]
[<InlineData("03-vbl_clear_time.nes")>]
[<InlineData("04-nmi_control.nes")>]
[<InlineData("05-nmi_timing.nes")>]
[<InlineData("06-suppression.nes")>]
[<InlineData("07-nmi_on_timing.nes")>]
[<InlineData("08-nmi_off_timing.nes")>]
[<InlineData("09-even_odd_frames.nes")>]
[<InlineData("10-even_odd_timing.nes")>]
let ``ppu_vbl_nmi が通過する`` (rom: string) =
    let result = BlarggPpuRunner.run (BlarggPpuRunner.ppuVblNmiRomPath rom) 30_000_000

    Assert.True(
        result.ExitCode = 0,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )
