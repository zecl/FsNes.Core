module FsNes.Core.Tests.Integration.Apu.DmcDmaTests

open Xunit
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggConsoleRunner

// 出典: blargg dmc_dma_during_read4（christopherpow/nes-test-roms）。結果は $6000 でなく画面に出る。
// dma_2007_read は CRC を印字するだけで、期待はソースのコメントにある 2 つ（"33 44" = 159A7A8F、"44 55" = 5E3DF9C4）。
// リセット時の CPU と PPU の位相で変わるので、どちらも合格にする。ほかの 3 本は "Passed" を印字する。

let private romTest (name: string) =
    let r = run (dmcDmaRomPath name) 3_000_000
    Assert.True(r.Passed, $"{name}: passed={r.Passed} steps={r.Steps} timedOut={r.TimedOut}\n{r.Screen}")

/// 画面の最後の行（印字した CRC）
let private lastLine (screen: string) =
    screen.Split('\n')
    |> Array.map (fun l -> l.Trim())
    |> Array.filter (fun l -> l <> "")
    |> Array.last

[<RomFact("dmc_dma/dma_4016_read.nes"); Trait("Category", "Rom")>]
let ``dmc_dma_during_read4 dma_4016_read が通過する`` () = romTest "dma_4016_read.nes"

[<RomFact("dmc_dma/dma_2007_read.nes"); Trait("Category", "Rom")>]
let ``dmc_dma_during_read4 dma_2007_read はソースに書かれた CRC のどちらかを印字する`` () =
    let r = run (dmcDmaRomPath "dma_2007_read.nes") 3_000_000
    let crc = lastLine r.Screen

    Assert.True(crc = "159A7A8F" || crc = "5E3DF9C4", $"dma_2007_read: CRC {crc}（期待 159A7A8F か 5E3DF9C4）\n{r.Screen}")

// $2007 を 2 サイクル続けて読む ROM で、CRC を印字するだけ。期待はソースのコメントに 4 つあり、CPU と PPU の位相で変わる。
[<RomFact("dmc_dma/double_2007_read.nes"); Trait("Category", "Rom")>]
let ``dmc_dma_during_read4 double_2007_read はソースに書かれた CRC のどれかを印字する`` () =
    let r = run (dmcDmaRomPath "double_2007_read.nes") 3_000_000
    let crc = lastLine r.Screen

    Assert.True(
        List.contains crc [ "85CFD627"; "F018C287"; "440EF923"; "E52F41A5" ],
        $"double_2007_read: CRC {crc}（期待 85CFD627 / F018C287 / 440EF923 / E52F41A5）\n{r.Screen}"
    )

[<RomFact("dmc_dma/dma_2007_write.nes"); Trait("Category", "Rom")>]
let ``dmc_dma_during_read4 dma_2007_write が通過する`` () = romTest "dma_2007_write.nes"

[<RomFact("dmc_dma/read_write_2007.nes"); Trait("Category", "Rom")>]
let ``dmc_dma_during_read4 read_write_2007 が通過する`` () = romTest "read_write_2007.nes"
