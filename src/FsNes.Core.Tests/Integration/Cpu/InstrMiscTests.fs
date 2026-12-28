module FsNes.Core.Tests.Integration.Cpu.InstrMiscTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg instr_misc（christopherpow/nes-test-roms）。$6000 = 0 が通過。
[<Fact>]
[<Trait("Category", "Rom")>]
let ``instr_misc が通過する（abs,X と分岐先の折り返し、ダミーリードの全4サブテスト）`` () =
    let result = BlarggPpuRunner.run (BlarggPpuRunner.instrMiscRomPath ()) 60_000_000

    Assert.True(
        result.ExitCode = 0,
        $"exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )
