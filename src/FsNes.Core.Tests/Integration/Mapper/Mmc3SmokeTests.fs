module FsNes.Core.Tests.Integration.Mapper.Mmc3SmokeTests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggPpuRunner

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``MMC3 カートリッジは起動しフレームを進める`` () =
    let romPath = mmc3TestRomPath "1-clocking.nes"

    match NesMachine.loadRom romPath with
    | Error e -> failwith $"MMC3 ROM 読み込み失敗: {e}"
    | Ok initial ->
        let targetFrames = 3UL
        let stepCap = 3_000_000

        let mutable m = initial
        let mutable steps = 0

        while (NesMachine.ppu m).FrameCount < targetFrames && steps < stepCap do
            m <-
                match NesMachine.step m with
                | Ok m' -> m'
                | Error e -> failwith $"ステップ失敗 (step {steps}): {e}"

            steps <- steps + 1

        Assert.True(
            (NesMachine.ppu m).FrameCount >= targetFrames,
            $"MMC3 のフレームが進行しなかった: frames={(NesMachine.ppu m).FrameCount} steps={steps}"
        )

[<RomFact("mmc3_test/3-A12_clocking.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 3-A12_clocking が通過する`` () =
    let romPath = mmc3TestRomPath "3-A12_clocking.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"3-A12_clocking: {result.Message.Trim()} (exit={result.ExitCode})")

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 1-clocking が通過する`` () =
    let romPath = mmc3TestRomPath "1-clocking.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"1-clocking: {result.Message.Trim()} (exit={result.ExitCode})")

[<RomFact("mmc3_test/2-details.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 2-details が通過する`` () =
    let romPath = mmc3TestRomPath "2-details.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"2-details: {result.Message.Trim()} (exit={result.ExitCode})")

[<RomFact("mmc3_test/4-scanline_timing.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 4-scanline_timing が通過する`` () =
    let romPath = mmc3TestRomPath "4-scanline_timing.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"4-scanline_timing: {result.Message.Trim()} (exit={result.ExitCode})")

[<RomFact("mmc3_test/5-MMC3.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 5-MMC3 が通過する`` () =
    let romPath = mmc3TestRomPath "5-MMC3.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"5-MMC3: {result.Message.Trim()} (exit={result.ExitCode})")

[<RomFact("mmc3_test/6-MMC6.nes"); Trait("Category", "Rom")>]
let ``mmc3_test 6-MMC6 が通過する`` () =
    let romPath = mmc3TestRomPath "6-MMC6.nes"

    let result = run romPath 30_000_000
    Assert.True(result.ExitCode = 0, $"6-MMC6: {result.Message.Trim()} (exit={result.ExitCode})")

// 5 と 6 は MMC3 の別の版を見るので、1 つの版では片方しか通らない（readme）。6-MMC3_alt は HeaderOverride が submapper 4 にする。
[<Theory; Trait("Category", "Rom")>]
[<InlineData("1-clocking.nes")>]
[<InlineData("2-details.nes")>]
[<InlineData("3-A12_clocking.nes")>]
[<InlineData("4-scanline_timing.nes")>]
[<InlineData("5-MMC3.nes")>]
[<InlineData("6-MMC3_alt.nes")>]
let ``mmc3_test_2 が通過する`` (rom: string) =
    let result = run (mmc3Test2RomPath rom) 30_000_000
    Assert.True(result.ExitCode = 0, $"{rom}: {result.Message.Trim()} (exit={result.ExitCode})")
