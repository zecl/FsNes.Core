module FsNes.Core.Tests.Integration.Cpu.InstrTimingTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg instr_timing（christopherpow/nes-test-roms）。$6000 = 0 が通過。instr_timing.nes は rom_singles の 2 本をまとめた版。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("rom_singles/1-instr_timing.nes")>]
[<InlineData("rom_singles/2-branch_timing.nes")>]
[<InlineData("instr_timing.nes")>]
let ``instr_timing が通過する（非公式も含む命令のサイクル数）`` (rom: string) =
    let result = BlarggPpuRunner.run (BlarggPpuRunner.instrTimingRomPath rom) 60_000_000

    Assert.True(
        result.ExitCode = 0,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )
