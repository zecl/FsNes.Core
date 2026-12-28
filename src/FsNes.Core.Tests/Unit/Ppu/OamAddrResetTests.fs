module FsNes.Core.Tests.Unit.Ppu.OamAddrResetTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// 描画が有効な行のドット 257〜320 で OAMADDR が 0 に戻る。
// 出典: https://www.nesdev.org/wiki/PPU_registers の「Values during rendering」

let private at (scanline: int) (cycle: int) (mask: byte) : PpuState =
    let ppu = PpuState.create ()
    ppu.Scanline <- scanline
    ppu.Cycle <- cycle
    ppu.Mask <- mask
    ppu.OamAddr <- 5uy
    ppu

let private bus () =
    PpuBus(Array.zeroCreate 0x2000, Horizontal)

let private runTo (dot: int) (ppu: PpuState) : unit =
    let b = bus ()

    while ppu.Cycle < dot do
        Ppu.stepMany ppu b (min (dot - ppu.Cycle) (PpuTiming.dotsUntilEvent ppu))
        |> ignore

[<Theory>]
[<InlineData(0, 0x08uy, 0uy)>]
[<InlineData(239, 0x10uy, 0uy)>]
[<InlineData(261, 0x08uy, 0uy)>]
[<InlineData(261, 0x10uy, 0uy)>]
[<InlineData(100, 0x00uy, 5uy)>]
[<InlineData(240, 0x18uy, 5uy)>]
[<InlineData(250, 0x18uy, 5uy)>]
let ``描画が有効な行を過ぎると OAMADDR は 0 になる`` (scanline: int, mask: byte, expected: byte) =
    let ppu = at scanline 200 mask
    runTo 330 ppu
    ppu.OamAddr |> should equal expected

[<Theory>]
[<InlineData(256, 5uy)>]
[<InlineData(257, 0uy)>]
[<InlineData(320, 0uy)>]
[<InlineData(321, 5uy)>]
let ``$2003 への書き込みは、ドット 257 から 320 のあいだ残らない`` (dot: int, expected: byte) =
    let ppu = at 100 dot 0x18uy
    PpuRegisters.writeOamAddr ppu 5uy |> ignore
    ppu.OamAddr |> should equal expected

[<Fact>]
let ``プリレンダー行のドット 257 の $2004 は OAM の先頭を読み、書き込みは無視する`` () =
    let ppu = at 261 257 0x18uy
    ppu.Oam.[0] <- 0x11uy
    ppu.Oam.[5] <- 0x55uy
    PpuRegisters.readOamData ppu |> should equal 0x11uy
    ppu.OamAddr <- 5uy
    PpuRegisters.writeOamData ppu 0x22uy |> ignore
    ppu.Oam.[0] |> should equal 0x11uy
    ppu.Oam.[5] |> should equal 0x55uy
    ppu.OamAddr |> should equal 0uy

[<Theory>]
[<InlineData(0, 0x08uy, false)>]
[<InlineData(100, 0x10uy, false)>]
[<InlineData(239, 0x18uy, false)>]
[<InlineData(261, 0x08uy, false)>]
[<InlineData(261, 0x10uy, false)>]
[<InlineData(100, 0x00uy, true)>]
[<InlineData(261, 0x00uy, true)>]
[<InlineData(240, 0x18uy, true)>]
[<InlineData(241, 0x18uy, true)>]
[<InlineData(260, 0x18uy, true)>]
let ``描画中の $2004 への書き込みは、OAM を変えず、OAMADDR を次の 4 の倍数へ進める`` (scanline: int, mask: byte, written: bool) =
    for dot in [ 0; 64; 256; 321; 340 ] do
        let ppu = at scanline dot mask
        ppu.Oam.[5] <- 0x55uy
        PpuRegisters.writeOamData ppu 0x22uy |> ignore
        ppu.Oam.[5] |> should equal (if written then 0x22uy else 0x55uy)
        ppu.OamAddr |> should equal (if written then 6uy else 8uy)
        ppu.OpenBus |> should equal 0x22uy

[<Fact>]
let ``区間の途中で描画を切っても入れても、OAMADDR は 0 になる`` () =
    let off = at 100 258 0x18uy
    PpuRegisters.writeMask off 0uy |> ignore
    off.OamAddr |> should equal 0uy
    let on = at 100 300 0uy
    PpuRegisters.writeMask on 0x08uy |> ignore
    on.OamAddr |> should equal 0uy
