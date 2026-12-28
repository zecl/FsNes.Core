module FsNes.Core.Tests.Integration.Cpu.CpuExecSpaceTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_exec_space（christopherpow/nes-test-roms）。readme の期待は、書き込み専用の APU ポートと空きの I/O 空間が open bus を返すこと。
// ExitCode だけでは別の理由で 0 になっても分からないので、ROM が出す Passed も見る。
[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_exec_space apu が完全通過する`` () =
    let r = BlarggPpuRunner.run (BlarggPpuRunner.cpuExecSpaceApuRomPath ()) 40_000_000

    let diag =
        $"exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} msg=[{r.Message.Trim()}]"

    Assert.True(not r.TimedOut, $"timed out: {diag}")
    Assert.True(r.ExitCode = 0, $"expected ExitCode=0 (full pass): {diag}")
    Assert.Contains("Passed", r.Message)

[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_exec_space ppuio が完全通過する`` () =
    let r = BlarggPpuRunner.run (BlarggPpuRunner.cpuExecSpacePpuioRomPath ()) 40_000_000

    let diag =
        $"exit={r.ExitCode} steps={r.Steps} timedout={r.TimedOut} msg=[{r.Message.Trim()}]"

    Assert.True(not r.TimedOut, $"timed out: {diag}")
    Assert.True(r.ExitCode = 0, $"expected ExitCode=0 (full pass): {diag}")
    Assert.Contains("Passed", r.Message)
