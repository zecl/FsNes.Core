module FsNes.Core.Tests.Integration.Ppu.FullPaletteTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// full_palette。合否を出さず、画で判定する。
// 描画を止めたまま $2007 に書き続け、V が指すパレットの色を画面に並べる。
// ソースの計算: 横は $x0〜$xD の 14 列（1 列 18 ドット）、縦は 1 段 6 ライン。4 段で明るさが一巡し、$2001 の強調が 1 つ進む。

[<Literal>]
let private Grid = "full_palette/full_palette.nes"

[<Literal>]
let private Smooth = "full_palette/full_palette_smooth.nes"

[<Literal>]
let private Flowing = "full_palette/flowing_palette.nes"

let private frameAt (count: int) (rom: string) : uint32[] =
    match NesEmulator.LoadRom(TestRomPaths.rom rom) with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        for _ in 1..count do
            emu.RunFrame()

        Array.copy emu.FrameBuffer

let private frameOf (rom: string) : uint32[] = frameAt 120 rom

[<RomFact(Grid); Trait("Category", "Rom")>]
let ``full_palette は、色の番号と強調の順に格子が並ぶ`` () =
    let fb = frameOf Grid
    let colors = Palette.tinted false Palette.nesColors

    let actual =
        [ for step in 0..31 do
              for column in 0..13 do
                  let x = if column = 0 then 8 else 7 + 18 * column
                  yield step, column, fb.[(28 + 6 * step) * 256 + x] ]

    let expected =
        [ for step in 0..31 do
              for column in 0..13 do
                  yield step, column, colors.[(step / 4) * 64 + (step % 4) * 16 + column] ]

    actual |> should equal expected

[<RomFact(Smooth); Trait("Category", "Rom")>]
let ``full_palette_smooth は、full_palette と同じ色を並べ替えて出す`` () =
    set (frameOf Smooth) |> should equal (set (frameOf Grid))

// 行ごとに明るさと強調を、18 ドットの列ごとに色相を選び、どちらも毎コマ動かす
[<RomFact(Flowing); Trait("Category", "Rom")>]
let ``flowing_palette は、どの行も明るさと強調が 1 組で、どの列も色相が 1 つ`` () =
    let colors = Palette.tinted false Palette.nesColors
    let columns = [ for i in 0..9 -> 48 + 18 * i ]
    let lines = [ 8..227 ]

    for count in [ 600; 1200; 2400 ] do
        let fb = frameAt count Flowing
        let at line x = fb.[line * 256 + x]

        let hues =
            columns
            |> List.map (fun x ->
                [ for hue in 1..12 do
                      let shades =
                          set [ for row in 0..31 -> colors.[(row / 4) * 64 + (row % 4) * 16 + hue] ]

                      if lines |> List.forall (fun line -> shades.Contains(at line x)) then
                          hue ])

        hues |> List.map List.length |> should equal (List.replicate 10 1)

        let rows =
            lines
            |> List.map (fun line ->
                [ 0..31 ]
                |> List.filter (fun row ->
                    List.forall2
                        (fun x (hue: int list) -> at line x = colors.[(row / 4) * 64 + (row % 4) * 16 + hue.Head])
                        columns
                        hues))

        rows |> List.filter List.isEmpty |> should equal ([]: int list list)
        rows |> List.distinct |> List.length |> should be (greaterThan 12)

// full_nes_palette（blargg）。描画を切ったまま行の途中でパレットを書き換え、22 行目から 6 ラインずつ 32 段に色を並べる。
// 段 b は明るさ 3 - b / 8、強調 b % 8。18 ドットの列 c が色相 c。左端の列は 1 コマごとに 0〜2 ドットずれる。
[<Literal>]
let private FullNes = "full_nes_palette/full_nes_palette.nes"

[<RomFact(FullNes); Trait("Category", "Rom")>]
let ``full_nes_palette は、強調と明るさの段ごとに 448 通りの色を並べる`` () =
    // 64 色すべて違う色を入れて、強調つきの 512 色から (強調 <<< 6) ||| 色の番号 を引く
    let codes =
        Array.init 64 (fun i -> 0xFFFF0000u ||| (uint32 (255 - i) <<< 8) ||| uint32 (255 - 2 * i))

    let entry = System.Collections.Generic.Dictionary<uint32, int>()

    Palette.tinted false codes
    |> Array.iteri (fun i c -> entry.TryAdd(c, i) |> ignore)

    match NesEmulator.LoadRom(TestRomPaths.rom FullNes) with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        (loaded :> ISystemPalette).SystemPalette <- codes
        let emu = loaded :> IEmulator

        for _ in 1..120 do
            emu.RunFrame()

        let expected =
            [ for band in 0..31 do
                  for line in 0..5 do
                      for column in 0..13 -> (band % 8) * 64 + (3 - band / 8) * 16 + column ]

        let all = set expected |> Set.add 0x0F

        for _ in 1..8 do
            emu.RunFrame()
            let at y x = entry.[emu.FrameBuffer.[y * 256 + x]]

            [ for band in 0..31 do
                  for line in 0..5 do
                      for column in 0..13 -> at (22 + 6 * band + line) (18 * column + 8) ]
            |> should equal expected

            emu.FrameBuffer |> Array.map (fun c -> entry.[c]) |> set |> should equal all
