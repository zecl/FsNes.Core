module FsNes.Core.Tests.Integration.Cpu.CpuResetTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_reset（christopherpow/nes-test-roms）。$6000 = $81 でリセットを求めてくるので runWithReset で回す。
// 電源投入では A・X・Y = 0、P = $34、S = $FD。リセットでは A・X・Y と RAM は変わらず、I が立ち、S は 3 減る。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("ram_after_reset.nes")>]
[<InlineData("registers.nes")>]
let ``cpu_reset が通過する`` (rom: string) =
    let r =
        BlarggPpuRunner.runWithReset (BlarggPpuRunner.cpuResetRomPath rom) 10_000_000

    Assert.True(r.ExitCode = 0, $"{rom}: exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} msg=[{r.Message}]")
