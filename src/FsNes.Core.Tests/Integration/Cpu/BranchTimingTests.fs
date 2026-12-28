module FsNes.Core.Tests.Integration.Cpu.BranchTimingTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg branch_timing_tests（christopherpow/nes-test-roms）。結果は画面に出る（$6000 は使わない）。
// 2 と 3 は、分岐命令自身がページの境目に跨る場合も見る。instr_timing はここを見ない。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("1.Branch_Basics.nes")>]
[<InlineData("2.Backward_Branch.nes")>]
[<InlineData("3.Forward_Branch.nes")>]
let ``branch_timing_tests が通過する`` (rom: string) =
    let r =
        BlarggPpuRunner.runUntilHang (BlarggPpuRunner.branchTimingRomPath rom) 20_000_000

    Assert.True(r.ExitCode = 0, $"{rom}: exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} screen=[{r.Message}]")
