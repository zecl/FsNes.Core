module FsNes.Core.Tests.Integration.Cpu.CpuDummyReadsTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_dummy_reads（christopherpow/nes-test-roms）。合格は画面の "Passed"。
[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_dummy_reads が通過する（indexed の上位バイトを直す前の番地も読む）`` () =
    let result =
        BlarggConsoleRunner.run (BlarggConsoleRunner.cpuDummyReadsRomPath ()) 20_000_000

    Assert.True(
        result.Passed,
        $"passed={result.Passed} timedout={result.TimedOut} steps={result.Steps}\nscreen=\n{result.Screen}"
    )
