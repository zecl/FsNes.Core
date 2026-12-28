module FsNes.Core.Tests.Integration.Cpu.CpuInterruptsTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_interrupts_v2（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("rom_singles/1-cli_latency.nes")>]
[<InlineData("rom_singles/2-nmi_and_brk.nes")>]
[<InlineData("rom_singles/3-nmi_and_irq.nes")>]
[<InlineData("rom_singles/4-irq_and_dma.nes")>]
[<InlineData("rom_singles/5-branch_delays_irq.nes")>]
[<InlineData("cpu_interrupts.nes")>]
let ``cpu_interrupts_v2 が通過する`` (rom: string) =
    let result =
        BlarggPpuRunner.run (BlarggPpuRunner.cpuInterruptsRomPath rom) 30_000_000

    Assert.True(
        result.ExitCode = 0 && not result.TimedOut,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )

// 出典: blargg_apu_2005.07.30。画面に結果の番号が出て、$01 が通過、$02 は割り込みが早い、$03 は遅い。
[<Fact; Trait("Category", "Rom")>]
let ``blargg_apu_2005 の 08.irq_timing が通過する`` () =
    let result =
        BlarggConsoleRunner.runUntilHaltScreen (TestRomPaths.romPath "blargg_apu_2005" "08.irq_timing.nes") 8_000_000

    Assert.True(
        result.Screen.Contains("$01"),
        $"timedout={result.TimedOut} steps={result.Steps} screen=\n{result.Screen}"
    )
