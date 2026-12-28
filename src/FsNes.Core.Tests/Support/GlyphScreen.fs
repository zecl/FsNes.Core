module FsNes.Core.Tests.Support.GlyphScreen

// タイル番号が ASCII でない ROM（ppu_read_buffer など）の画面を、CHR に描かれた絵で読む。

/// '#' が点灯の 8 行の絵を、8 バイトのビットプレーンへ変換する。左端が MSB。
let ofArt (art: string list) : byte[] =
    art
    |> List.map (fun line ->
        let mutable b = 0uy

        for x in 0..7 do
            if x < line.Length && line.[x] = '#' then
                b <- b ||| (1uy <<< (7 - x))

        b)
    |> List.toArray

/// 画面を絵として描き起こす（失敗したときの表示用）。
let renderScreen (tiles: byte[][], glyphOf: byte -> byte[]) : string =
    let sb = System.Text.StringBuilder()

    tiles
    |> Array.iteri (fun r row ->
        let glyphs = row |> Array.map glyphOf

        if glyphs |> Array.exists (Array.exists (fun b -> b <> 0uy)) then
            sb.AppendLine($"-- row {r}") |> ignore

            for y in 0..7 do
                for g in glyphs do
                    for x in 0..7 do
                        sb.Append(if (g.[y] >>> (7 - x)) &&& 1uy <> 0uy then '#' else '.') |> ignore

                sb.AppendLine() |> ignore)

    sb.ToString()

/// 期待する字の列が同じ行に続けて並ぶ、先頭の (row, col) を返す。行をまたぐ並びは数えない。
let findGlyphRun (tiles: byte[][]) (glyphOf: byte -> byte[]) (expected: byte[] list) : (int * int) option =
    let expected = List.toArray expected
    let width = expected.Length

    let matchesAt (row: byte[]) (col: int) =
        Array.forall2 (fun (e: byte[]) (t: byte) -> glyphOf t = e) expected (Array.sub row col width)

    tiles
    |> Array.indexed
    |> Array.tryPick (fun (r, row) ->
        [| 0 .. row.Length - width |]
        |> Array.tryFind (matchesAt row)
        |> Option.map (fun c -> (r, c)))
