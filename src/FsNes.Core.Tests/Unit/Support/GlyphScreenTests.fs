module FsNes.Core.Tests.Unit.Support.GlyphScreenTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Tests.Support

// 画面のタイルを、番号でなく描かれた絵で照合する。blargg の ppu_read_buffer はタイル番号が ASCII の並びでない

// テスト用の 2 グリフ（絵の意味はどうでもよく、区別できればよい）
let private glyphA =
    [ "##......"
      "##......"
      "##......"
      "##......"
      "##......"
      "##......"
      "##......"
      "........" ]

let private glyphB =
    [ "......##"
      "......##"
      "......##"
      "......##"
      "......##"
      "......##"
      "......##"
      "........" ]

[<Fact>]
let ``ofArt は '#' を 1 ビットへ変換する（左端が MSB）`` () =
    let g = GlyphScreen.ofArt [ "#......."; "......."; ""; ""; ""; ""; ""; "" ]
    g.[0] |> should equal 0x80uy

    let g2 = GlyphScreen.ofArt [ "########"; ""; ""; ""; ""; ""; ""; "" ]
    g2.[0] |> should equal 0xFFuy

    let g3 = GlyphScreen.ofArt [ "..##...."; ""; ""; ""; ""; ""; ""; "" ]
    g3.[0] |> should equal 0x30uy

[<Fact>]
let ``ofArt は 8 バイトを返す`` () =
    let g = GlyphScreen.ofArt [ ""; ""; ""; ""; ""; ""; ""; "" ]
    g.Length |> should equal 8

// タイル番号 1=glyphA / 2=glyphB / それ以外=空白、という架空の CHR を組む。
let private glyphOf (tile: byte) : byte[] =
    match tile with
    | 1uy -> GlyphScreen.ofArt glyphA
    | 2uy -> GlyphScreen.ofArt glyphB
    | _ -> Array.zeroCreate 8

let private screenOf (rows: byte[] list) : byte[][] = rows |> List.toArray

[<Fact>]
let ``findGlyphRun は期待グリフ列が並ぶ位置を返す`` () =
    let tiles =
        screenOf
            [ [| 0uy; 0uy; 0uy; 0uy |] //
              [| 0uy; 1uy; 2uy; 0uy |] ]

    let expected = [ GlyphScreen.ofArt glyphA; GlyphScreen.ofArt glyphB ]

    match GlyphScreen.findGlyphRun tiles glyphOf expected with
    | Some(row, col) ->
        row |> should equal 1
        col |> should equal 1
    | None -> failwith "見つかるはずの位置で None が返った"

[<Fact>]
let ``findGlyphRun は期待グリフ列が無ければ None を返す`` () =
    let tiles =
        screenOf
            [ [| 0uy; 0uy; 0uy; 0uy |] //
              [| 0uy; 2uy; 1uy; 0uy |] ] // 順序が逆

    let expected = [ GlyphScreen.ofArt glyphA; GlyphScreen.ofArt glyphB ]

    // should equal None は期待値の側の型推論で落ちるので、match で見る
    match GlyphScreen.findGlyphRun tiles glyphOf expected with
    | Some(row, col) -> failwith $"None を期待したが ({row}, {col}) が返った"
    | None -> ()

// 行をまたぐと、画面の右端で切れた単語を誤って見つける
[<Fact>]
let ``findGlyphRun は行をまたぐ並びを検出しない`` () =
    let tiles =
        screenOf
            [ [| 0uy; 0uy; 0uy; 1uy |] // 行末に A
              [| 2uy; 0uy; 0uy; 0uy |] ] // 次の行頭に B

    let expected = [ GlyphScreen.ofArt glyphA; GlyphScreen.ofArt glyphB ]

    match GlyphScreen.findGlyphRun tiles glyphOf expected with
    | Some(row, col) -> failwith $"行またぎを検出してしまった: ({row}, {col})"
    | None -> ()

[<Fact>]
let ``findGlyphRun はタイル番号でなくグリフの中身で一致する`` () =
    let tiles = screenOf [ [| 0uy; 9uy; 2uy; 0uy |] ] // 9 番は未知だがグリフは A と同じ

    let glyphOf' (tile: byte) =
        if tile = 9uy then
            GlyphScreen.ofArt glyphA
        else
            glyphOf tile

    let expected = [ GlyphScreen.ofArt glyphA; GlyphScreen.ofArt glyphB ]

    match GlyphScreen.findGlyphRun tiles glyphOf' expected with
    | Some(row, col) ->
        row |> should equal 0
        col |> should equal 1
    | None -> failwith "グリフが一致しているのに None が返った"

[<Fact>]
let ``renderScreen はインクのある行だけを絵として描く`` () =
    let tiles =
        screenOf
            [ [| 0uy; 0uy |] // 全部空白 → 出力しない
              [| 1uy; 2uy |] ]

    let lines =
        GlyphScreen.renderScreen(tiles, glyphOf).TrimEnd().Split('\n')
        |> Array.map (fun l -> l.TrimEnd('\r'))

    // インクのある row 1 だけが「ラベル 1 行 + 8 スキャンライン」で出る（row 0 は出ない）。
    lines.Length |> should equal 9
    lines.[0] |> should equal "-- row 1"
    // 左タイル=A（左端 2px）+ 右タイル=B（右端 2px）
    lines.[1] |> should equal "##............##"
    // グリフの最終行は両方とも消灯
    lines.[8] |> should equal "................"
