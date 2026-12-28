module FsNes.Core.Tests.Integration.Ppu.ScrollTests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// scrolltest/scroll（Cadaver）。合否を出さず、画で判定する。
// 上の画面は 1 枚のネームテーブルを縦横に流し、スプライト 0 の当たりで下の板（$2400 の頭から）へ切り替える。
// 行 193 から数行は、描画を切って戻す途中なので見ない。

[<Literal>]
let private Rom = "scrolltest/scroll.nes"

[<Literal>]
let private PanelTop = 193

[<Literal>]
let private Up = 0x10uy

[<Literal>]
let private Down = 0x20uy

[<Literal>]
let private Left = 0x40uy

[<Literal>]
let private Right = 0x80uy

/// 描き終わった画面を、ネームテーブルから作った絵と比べて、違うドットを返す
let private wrongDots (machine: NesMachine) (scrollX: int) (scrollY: int) (split: bool) : (int * int) list =
    let bus = NesMachine.ppuBus machine
    let screen = (NesMachine.ppu machine).FrameBuffer
    let names = Array.init 0x800 (fun i -> int (bus.Peek(0x2000us + uint16 i)))
    let chr = Array.init 0x1000 (fun i -> int (bus.Peek(uint16 i)))

    let colors =
        Array.init 16 (fun i -> bus.Palette.[int bus.PaletteRam.[if i % 4 = 0 then 0 else i] &&& 0x3F])

    let dot (table: int) (x: int) (y: int) : uint32 =
        let at = names.[table + y / 8 * 32 + x / 8] * 16 + y % 8

        let bit plane =
            (chr.[at + plane * 8] >>> (7 - x % 8)) &&& 1

        let group =
            names.[table + 0x3C0 + y / 32 * 8 + x / 32]
            >>> (y / 16 % 2 * 4 + x / 16 % 2 * 2)

        match bit 0 + bit 1 * 2 with
        | 0 -> colors.[0]
        | color -> colors.[group % 4 * 4 + color]

    [ for y in 0..239 do
          for x in 0..255 do
              let want =
                  if y < PanelTop - 1 then
                      if x < 8 then
                          Some colors.[0]
                      else
                          Some(dot 0 ((x + scrollX + 248) % 256) ((y + scrollY + 16) % 240))
                  elif split && y >= PanelTop + 3 then
                      Some(dot 0x400 x (y - PanelTop))
                  else
                      None

              if want |> Option.exists (fun color -> color <> screen.[y * 256 + x]) then
                  yield x, y ]

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``scroll は、縦横に流しても上の画面と下の板が崩れない`` () =
    match NesMachine.loadRom (TestRomPaths.rom Rom) with
    | Error e -> failwithf "%A" e
    | Ok machine ->
        let mutable mask = 0uy
        let mutable scroll = 0, 0

        /// 次に見える行を描き終わるまで進める。位置は、ROM が $2005 に書き終えて描画を始めたときの変数から取る
        let nextPicture () =
            let ppu () = NesMachine.ppu machine
            let mutable line = (ppu ()).Scanline

            while not ((ppu ()).Scanline >= 240 && line < 240) do
                line <- (ppu ()).Scanline
                NesMachine.stepInPlace machine |> ignore

                if (ppu ()).Mask <> mask then
                    mask <- (ppu ()).Mask

                    if mask = 0x18uy then
                        scroll <- int (NesMachine.peek machine 0x05us), int (NesMachine.peek machine 0x06us)

            NesMachine.stepInPlace machine |> ignore

        for _ in 1..60 do
            nextPicture ()

        let seen = System.Collections.Generic.HashSet<int * int>()
        let mutable panels = 0

        for buttons, frames in [ Right ||| Down, 150; Left, 150; Up, 200; Right, 100 ] do
            NesMachine.setInput machine 0 buttons

            for frame in 1..frames do
                nextPicture ()
                let x, y = scroll
                seen.Add scroll |> ignore

                // 横が 8 で割って 1 余る位置では、目印の絵とスプライト 0 がドット 255 でしか重ならない。
                // ドット 255 では当たらないので、板は下の行で始まるか、出ない。ここは見ない。
                let split = x % 8 <> 1

                if split then
                    panels <- panels + 1

                let wrong = wrongDots machine x y split

                Assert.True(
                    wrong.IsEmpty,
                    $"ボタン {buttons:X2} の {frame} コマ目、位置 {x},{y}: {wrong.Length} ドット違う {List.truncate 5 wrong}"
                )

        Assert.True(seen.Count > 200, $"流れた位置が {seen.Count} か所しか無い")
        Assert.True(panels > 500, $"板の出たコマが {panels} しか無い")
