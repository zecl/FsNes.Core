module FsNes.Core.Tests.Integration.Cpu.CpuDummyWritesTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: blargg cpu_dummy_writes（christopherpow/nes-test-roms）。ExitCode 0 が通過。
// PASSED のタイル番号が ASCII とずれていて画面からは読めないので、$6000 で判定する。

let private romPath (filename: string) =
    TestRomPaths.romPath "cpu_dummy_writes" filename

[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_dummy_writes_oam が通過する（RMW 命令は元の値と直した値を 2 回書く）`` () =
    let result = BlarggPpuRunner.run (romPath "cpu_dummy_writes_oam.nes") 20_000_000

    Assert.True(result.ExitCode = 0, $"ExitCode={result.ExitCode}\nmessage=\n{result.Message}")

[<Fact>]
[<Trait("Category", "Rom")>]
let ``cpu_dummy_writes_ppumem が通過する（PPU の open bus も要る）`` () =
    let result = BlarggPpuRunner.run (romPath "cpu_dummy_writes_ppumem.nes") 20_000_000

    Assert.True(result.ExitCode = 0, $"ExitCode={result.ExitCode}\nmessage=\n{result.Message}")
