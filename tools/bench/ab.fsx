// 2 つの ref の FsNes.Core を同じベンチで A/B/B/A の順に回し、区切りの最良値で比べる。
// 使い方: dotnet fsi tools/bench/ab.fsx <refA> <refB> [--aot] [--rounds 2] [--cpu 2] [--frames 3000] [--warmup 600] [--preheat 10（--aot は 2）] [--fail-over 10] [--load] [rom ...]
// --fail-over N: どれかの ROM で B の最良が A より N% を超えて遅ければ exit 1。
#load "refs.fsx"

open System
open Common
open Refs

type Row =
    { Label: string
      Runtime: string
      Key: string
      Best: float
      Median: float
      Alloc: float
      Jitted: float
      Hash: string }

let usage =
    "使い方: dotnet fsi tools/bench/ab.fsx <refA> <refB> [--aot] [--rounds N] [--cpu N] [--frames N] [--warmup N] [--preheat N] [--fail-over N] [--load] [rom ...]"

let median (xs: float list) = (List.sort xs).[xs.Length / 2]

main (fun () ->
    let opts, rest =
        arguments [ "--aot"; "--load" ] [ "--rounds"; "--cpu"; "--frames"; "--warmup"; "--preheat"; "--fail-over" ]

    match rest with
    | refA :: refB :: roms ->
        let rounds = intOption "--rounds" 1 2 opts
        let cpu = intOption "--cpu" -1 -1 opts
        let frames = intOption "--frames" 1 3000 opts
        let warmup = intOption "--warmup" 0 600 opts

        let preheat =
            intOption "--preheat" 0 (if opts.ContainsKey "--aot" then 2 else 10) opts

        let failOver = opts |> Map.tryFind "--fail-over" |> Option.map (num "--fail-over")
        let romList = romsOr roms

        let names =
            if opts.ContainsKey "--load" then
                [ ""; "/load*100" ]
            else
                [ "" ]

        let runAll (v: Version) (label: string) =
            let args =
                [ "--frames"
                  string frames
                  "--warmup"
                  string warmup
                  "--preheat"
                  string preheat
                  if cpu >= 0 then
                      "--cpu"
                      string cpu
                  if opts.ContainsKey "--load" then
                      "--load" ]

            romList
            |> List.indexed
            |> List.collect (fun (i, rom) ->
                benchRows v label args names rom
                |> List.map (fun c ->
                    let field i what = num $"{c[2]} の{what}" c[i]
                    field 3 " ns" |> ignore
                    field 7 " gen0" |> ignore

                    { Label = c[0]
                      Runtime = c[1]
                      Key = $"{i + 1}:{c[2]}"
                      Best = field 4 "最良" |> positive $"{c[2]} の最良"
                      Median = field 5 "中央" |> positive $"{c[2]} の中央"
                      Alloc = field 6 "確保量"
                      Jitted = field 10 " JIT の数"
                      Hash = c[8] + c[9] }))

        withBuilds (opts.ContainsKey "--aot") refA refB (fun a b ->
            let rows =
                [ for r in 1..rounds do
                      for v, label in [ (a, "A"); (b, "B"); (b, "B"); (a, "A") ] do
                          eprintfn $"-- 回 {r}: {label}"
                          yield! runAll v label ]

            printfn
                $"A = {a.Ref}（{a.Sha}）  B = {b.Ref}（{b.Sha}）  runtime = {rows.Head.Runtime}  rounds = {rounds}  frames = {frames}"

            printfn "rom\tA最良ns\tB最良ns\t差%%\tA中央ns\tB中央ns\t差%%\tA確保B/f\tB確保B/f\t出力\tA計測中JIT\tB計測中JIT"
            let text (v: float) = v.ToString inv
            let diff x y = (percent x y).ToString("F1", inv)

            let results =
                rows
                |> List.groupBy _.Key
                |> List.map (fun (key, all) ->
                    let pick label f =
                        all |> List.filter (fun r -> r.Label = label) |> List.map f

                    let bestA, bestB = List.min (pick "A" _.Best), List.min (pick "B" _.Best)
                    let midA, midB = median (pick "A" _.Median), median (pick "B" _.Median)
                    let same = (all |> List.distinctBy _.Hash).Length = 1

                    printfn
                        "%s"
                        (String.Join(
                            "\t",
                            [ key
                              text bestA
                              text bestB
                              diff bestA bestB
                              text midA
                              text midB
                              diff midA midB
                              text (median (pick "A" _.Alloc))
                              text (median (pick "B" _.Alloc))
                              (if same then "同じ" else "違う")
                              text (median (pick "A" _.Jitted))
                              text (median (pick "B" _.Jitted)) ]
                        ))

                    key, same, percent bestA bestB)

            if results |> List.exists (fun (_, same, _) -> not same) then
                printfn "出力が違う ROM がある。速さの比較の前に、振る舞いが変わっていないかを見る"

            let slower =
                results
                |> List.filter (fun (_, _, d) -> failOver |> Option.exists (fun limit -> d > limit))
                |> List.map (fun (key, _, d) -> $"""{key} +{d.ToString("F1", inv)}%%""")

            if slower.IsEmpty then
                0
            else
                printfn $"""B が A より {text failOver.Value}%% を超えて遅い: {String.Join(", ", slower)}"""
                1)
    | _ ->
        eprintfn "%s" usage
        2)
