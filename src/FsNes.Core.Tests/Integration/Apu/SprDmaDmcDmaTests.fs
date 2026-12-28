module FsNes.Core.Tests.Integration.Apu.SprDmaDmcDmaTests

open Xunit
open FsNes.Core.Tests.Support

// 出典: christopherpow/nes-test-roms sprdma_and_dmc_dma（ソースは koute/pinky の nes-testsuite にある）
// 通常版は OAM DMA の開始の前後を 1 サイクル刻みで、_512 は末端を、16 か所ずつ測って印字全体の CRC で照合する。
// CRC ではどこがずれたか分からないので、落ちたら Message の 16 個の値を見る。

let private sprDmaRomPath (filename: string) =
    TestRomPaths.romPath "sprdma_and_dmc_dma" filename

[<RomFact("sprdma_and_dmc_dma/sprdma_and_dmc_dma.nes"); Trait("Category", "Rom")>]
let ``sprdma_and_dmc_dma が通過する`` () =
    let r = BlarggPpuRunner.run (sprDmaRomPath "sprdma_and_dmc_dma.nes") 5_000_000
    Assert.True(r.ExitCode = 0, $"exit={r.ExitCode} msg={r.Message}")

[<RomFact("sprdma_and_dmc_dma/sprdma_and_dmc_dma_512.nes"); Trait("Category", "Rom")>]
let ``sprdma_and_dmc_dma_512 が通過する`` () =
    let r = BlarggPpuRunner.run (sprDmaRomPath "sprdma_and_dmc_dma_512.nes") 5_000_000
    Assert.True(r.ExitCode = 0, $"exit={r.ExitCode} msg={r.Message}")
