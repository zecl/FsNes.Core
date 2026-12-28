module FsNes.Core.Tests.Integration.Cpu.CpuTimingTest6Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_timing_test6（christopherpow/nes-test-roms）。分岐と HLT を除く命令のサイクル数を見る。結果は画面に出る。
// コントローラーの入力で試験の範囲が変わる ROM なので、画面に出る範囲の名前も確かめる。
[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_timing_test6 が通過する（official のみ）`` () =
    // 終わるまで約 587 万命令
    let r =
        BlarggPpuRunner.runUntilHang (BlarggPpuRunner.cpuTimingTest6RomPath ()) 20_000_000

    Assert.True(r.ExitCode = 0, $"exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} screen=[{r.Message}]")

    Assert.True(r.Message.Contains("OFFICIAL INSTRUCTIONS ONLY"), $"試験範囲が official のみでない可能性がある: screen=[{r.Message}]")
