module FsNes.Core.Tests.Unit.Apu.DmcDmaPlanTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// 出典: https://www.nesdev.org/wiki/DMA

[<Fact>]
let ``port は 4016 を player 1、4017 を player 2 にマップする`` () =
    DmcDma.port 0x4016us |> should equal (Some 0)
    DmcDma.port 0x4017us |> should equal (Some 1)

[<Fact>]
let ``port は非コントローラアドレスで None`` () =
    DmcDma.port 0x4015us |> should equal (None: int option)
    DmcDma.port 0x2007us |> should equal (None: int option)
    DmcDma.port 0x0000us |> should equal (None: int option)

[<Fact>]
let ``totalCycles は get-aligned で 3、put-aligned で 4`` () =
    // halt のサイクルが get なら 3、put なら揃える 1 サイクルが入って 4。出典: blargg dma_4016_read と sprdma_and_dmc_dma
    DmcDma.totalCycles true |> should equal 3
    DmcDma.totalCycles false |> should equal 4

[<Fact>]
let ``ExtraReads は halt 中の 1 回の余分なコントローラ読み出し`` () =
    // 出典: blargg dma_4016_read
    DmcDma.ExtraReads |> should equal 1
