// Fable で焼いた 2 つの JS 版を、プロセスを分けて A/B/B/A に回し、区切りの最良の中央値で比べる。
// V8 は起動ごとに最適化の決め方が変わるので、1 回の最良では揺れが 7 % ほど出る。プロセスを並べて中央値で読む。
// 中央値は標本が偶数なら真ん中 2 つの平均。ROM は ab.fsx と同じく「並べた順の番号:名前」で分ける。
// 使い方: dotnet fsi tools/bench/ab-js.fsx <buildA> <buildB> [--pairs 5] [--warmup 300] [--frames 1000] [rom ...]
// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache（測る道具の BenchJs.js がここに出る）
#load "../common.fsx"

open System
open System.Globalization
open System.IO
open Common

type Row =
    { Label: string
      Key: string
      Best: float }

let bench = Path.Combine(root, "tools/fable-parity/build/BenchJs.js")

// BenchJs.fs の既定と同じ 4 本
let defaultRoms =
    [ "samples/test-roms/nestest.nes"
      "samples/test-roms/instr_test_v5/all_instrs.nes"
      "samples/test-roms/mmc3_test/4-scanline_timing.nes"
      "samples/test-roms/apu_mixer/dmc.nes" ]

let number (opts: Map<string, string>) (name: string) (standard: int) (least: int) =
    match Map.tryFind name opts with
    | None -> Some standard
    | Some text ->
        match Int32.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture) with
        | true, n when n >= least -> Some n
        | _ -> None

let median (xs: float list) =
    let s = List.sort xs
    let h = s.Length / 2
    if s.Length % 2 = 1 then s[h] else (s[h - 1] + s[h]) / 2.0

let percent (a: float) (b: float) =
    (100.0 * (b - a) / a).ToString("F1", CultureInfo.InvariantCulture)

// 測れなかった ROM や値があれば、残りの標本だけで中央値を出さずに落とす
let measure (warmup: int) (frames: int) (roms: string list) (label: string) (build: string) =
    let out =
        output
            "node"
            ([ bench; "--no-hash"; "--build"; build; "--label"; label ]
             @ [ "--warmup"; string warmup; "--frames"; string frames ]
             @ roms)

    let lines = out.Split '\n' |> List.ofArray |> List.tail

    if lines.Length <> roms.Length then
        failwith $"{label} は ROM {roms.Length} 本のうち {lines.Length} 行しか出していない:\n{out}"

    [ for i, (rom, line) in List.indexed (List.zip roms lines) do
          let name = Path.GetFileNameWithoutExtension rom

          match line.TrimEnd('\r').Split '\t' with
          | c when c.Length > 4 && c[0] = label && c[2] = name ->
              match Double.TryParse(c[4], NumberStyles.Float, CultureInfo.InvariantCulture) with
              | true, best when Double.IsFinite best && best > 0.0 ->
                  { Label = label
                    Key = $"{i + 1}:{name}"
                    Best = best }
              | _ -> failwith $"{label} の {name} の最良が読めない: {line}"
          | _ -> failwith $"{label} の {i + 1} 行目が {name} の行ではない: {line}" ]

let compare (builds: string * string) (pairs: int) (frames: int) (rows: Row list) =
    let a, b = builds
    printfn $"A = {a}  B = {b}  プロセス = {pairs * 2} ずつ  frames = {frames}"
    printfn "rom\tA中央ns\tB中央ns\t差%%\tA最良ns\tB最良ns\t差%%"

    for key in rows |> List.map _.Key |> List.distinct do
        let best label =
            rows |> List.filter (fun r -> r.Key = key && r.Label = label) |> List.map _.Best

        let a, b = best "A", best "B"

        [ key
          string (median a)
          string (median b)
          percent (median a) (median b)
          string (List.min a)
          string (List.min b)
          percent (List.min a) (List.min b) ]
        |> String.concat "\t"
        |> printfn "%s"

main (fun () ->
    let opts, rest = arguments [] [ "--pairs"; "--warmup"; "--frames" ]

    match rest, number opts "--pairs" 5 1, number opts "--warmup" 300 0, number opts "--frames" 1000 1 with
    | a :: b :: roms, Some pairs, Some warmup, Some frames ->
        if not (File.Exists bench) then
            failwith $"{bench} が無い（dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache）"

        let roms = if roms.IsEmpty then defaultRoms else roms

        [ for i in 1..pairs do
              for label, build in [ "A", a; "B", b; "B", b; "A", a ] do
                  eprintfn $"-- {i}/{pairs}: {label}"
                  yield! measure warmup frames roms label build ]
        |> compare (a, b) pairs frames

        0
    | _ ->
        eprintfn
            "使い方: dotnet fsi tools/bench/ab-js.fsx <buildA> <buildB> [--pairs N] [--warmup N] [--frames N] [rom ...]"

        2)
