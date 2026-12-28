module FsNes.Core.Tests.Integration.Ppu.PpuOpenBusTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg ppu_open_bus（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Fact>]
[<Trait("Category", "Rom")>]
let ``ppu_open_bus が通過する（決まっていないビットの読み出しと、約 600 ミリ秒で 0 に落ちる動き）`` () =
    let r = BlarggPpuRunner.run (BlarggPpuRunner.ppuOpenBusRomPath ()) 40_000_000

    Assert.True(
        (r.ExitCode = 0),
        $"ppu_open_bus.nes: exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} msg=[{r.Message}]"
    )
