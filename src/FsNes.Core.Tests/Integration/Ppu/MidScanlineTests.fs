module FsNes.Core.Tests.Integration.Ppu.MidScanlineTests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// scanline/scanline（Quietust）。行の途中で $2001・$2000・$2005/$2006 を書き、右の列の星を隠す。星が見えたら失敗。
// 左の字は、名前テーブルと絵の表から作った絵と 1 ドットずつ比べる。
// 書く位置はコマによって 13 ドット散り、どのコマでも合う位置は無い。揺れが掛かる所は見ない。
// 1 段目は 189〜202 ドットに書くので、203 ドットより左の星。2 段目は 171〜184 ドットに書くので、184 ドットからの縦線のタイル。

[<Literal>]
let private Rom = "scanline/scanline.nes"

let private areas = [ 48, 95, 189, 203; 120, 167, 184, 192; 192, 223, 189, 189 ]

let private nextFrame (machine: NesMachine) : unit =
    let frame = (NesMachine.ppu machine).FrameCount

    while (NesMachine.ppu machine).FrameCount = frame do
        NesMachine.stepInPlace machine |> ignore

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``scanline は 3 段とも字が出て、星が出ない`` () =
    match NesMachine.loadRom (TestRomPaths.rom Rom) with
    | Error e -> failwithf "%A" e
    | Ok machine ->
        for _ in 1..100 do
            nextFrame machine

        let bus = NesMachine.ppuBus machine

        let opaque (x: int) (y: int) : bool =
            let tile = bus.Read(0x2000us + uint16 (y / 8 * 32 + x / 8))
            let at = 0x1000us + uint16 tile * 16us + uint16 (y % 8)
            ((bus.Read at ||| bus.Read(at + 8us)) >>> (7 - x % 8)) &&& 1uy <> 0uy

        for frame in 1..8 do
            nextFrame machine
            let screen = (NesMachine.ppu machine).FrameBuffer
            let back = screen.[0]

            let wrong =
                [ for top, bottom, textEnd, stars in areas do
                      for y in top..bottom do
                          for x in 0 .. textEnd - 1 do
                              if (screen.[y * 256 + x] <> back) <> opaque x y then
                                  yield x, y

                          for x in stars..255 do
                              if screen.[y * 256 + x] <> back then
                                  yield x, y ]

            Assert.True(wrong.IsEmpty, $"{frame} コマ目: {wrong.Length} ドット違う {List.truncate 5 wrong}")
