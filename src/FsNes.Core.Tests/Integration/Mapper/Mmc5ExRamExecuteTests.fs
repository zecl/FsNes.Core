module FsNes.Core.Tests.Integration.Mapper.Mmc5ExRamExecuteTests

open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// mmc5exram。合否を出さず、画で判定する。期待する画は、ROM の中の表・字・CHR と、$2000・$2001 に書く値から作る。
// 垂直帰線のたびにサインの表を引いて 6 本の帯の位置を決める。1 本は 5 ラインで、番号の小さい帯が手前。

[<Literal>]
let private Rom = "exram/mmc5exram.nes"

// スプライト 0 の下線は 22 ライン目に当たる。そこから命令を数えると、最初の書き込みが効くのは 24 ライン目
[<Literal>]
let private FirstLine = 24

[<Literal>]
let private BarLines = 0xBF

// 右端のタイルは、当たりを待つ 7 サイクルのループの抜け方で、$2000 の書き込みが読み出しの前にも後にもなる
[<Literal>]
let private Columns = 248

let private picture (rom: byte[]) (step: int) : uint32[] =
    let prg address = rom.[16 + address - 0xC000]
    let chr address = rom.[16 + 0x4000 + address]
    let colors = Palette.tinted false Palette.nesColors
    let lines = Array.zeroCreate<byte> 256

    for bar in 5..-1..0 do
        let top = int (prg (0xE44D + ((bar * 16 + step) &&& 0xFF)))
        let color = prg (0xE447 + bar)

        for offset, kind in [ 0, 0x80uy; 1, 0xC0uy; 2, 0xE0uy; 3, 0xC0uy; 4, 0x80uy ] do
            lines.[top + offset] <- color ||| kind

    [| for y in 0..239 do
           let line = y - FirstLine

           let value =
               if line >= 0 && line < BarLines then
                   lines.[line + 2]
               else
                   0uy

           let emphasis = int (value &&& 0x1Cuy) >>> 2
           let grey = value &&& 0x40uy <> 0uy
           let blank = value &&& 0x20uy <> 0uy
           let table = if value &&& 0xC0uy = 0x80uy then 0 else 0x1000

           for x in 0 .. Columns - 1 do
               let tile =
                   if blank then
                       0xFF
                   else
                       int (prg (0xE000 + y / 8 * 32 + x / 8))

               let bit plane =
                   int (chr (table + tile * 16 + plane * 8 + y % 8) >>> (7 - x % 8)) &&& 1

               let color = [| 0x1F; 0x1F; 0x00; 0x30 |].[bit 0 + 2 * bit 1]
               colors.[emphasis * 64 + (if grey then color &&& 0x30 else color)] |]

let private shown (emu: IEmulator) : uint32[] =
    [| for y in 0..239 do
           yield! Array.sub emu.FrameBuffer (y * 256) Columns |]

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5exram は、ExRAM で動くプログラムの決めた位置に 6 本の帯を出す`` () =
    let path = TestRomPaths.rom Rom
    let pictures = Array.init 256 (picture (File.ReadAllBytes path))

    match NesEmulator.LoadRom path with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        for _ in 1..60 do
            emu.RunFrame()

        let first = shown emu |> fun frame -> Array.tryFindIndex ((=) frame) pictures
        first |> Option.isSome |> should equal true

        let wrong =
            [ for later in 1..256 do
                  emu.RunFrame()

                  if shown emu <> pictures.[(first.Value + later) &&& 0xFF] then
                      later ]

        wrong |> should equal ([]: int list)
