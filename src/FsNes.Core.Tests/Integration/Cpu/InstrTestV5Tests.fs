module FsNes.Core.Tests.Integration.Cpu.InstrTestV5Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg instr_test-v5（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Fact; Trait("Category", "Rom")>]
let ``instr_test-v5 official_only が通過する（公式の命令すべて）`` () =
    let result =
        BlarggPpuRunner.run (BlarggPpuRunner.instrTestV5RomPath "official_only.nes") 400_000_000

    Assert.True(
        result.ExitCode = 0,
        $"official_only.nes: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )

[<Fact; Trait("Category", "Rom")>]
let ``instr_test-v5 all_instrs が通過する（公式と非公式の命令すべて）`` () =
    let result =
        BlarggPpuRunner.run (BlarggPpuRunner.instrTestV5RomPath "all_instrs.nes") 800_000_000

    Assert.True(
        result.ExitCode = 0,
        $"all_instrs.nes: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )
