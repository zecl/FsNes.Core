// 2 つの ref の FsNes.Core を NativeAOT で焼き、1 フレームの命令数（cachegrind）と確保量を比べる。機械の速さに左右されない門。
// 使い方: dotnet fsi tools/bench/instr.fsx <refA> <refB> [--frames 200] [--fail-over 2] [--alloc-slack 8] [rom[@M] ...]
// 命令数は、M フレームと M + --frames フレームを別のプロセスで数えた差を --frames で割る（起動と ROM の読み込みを除く）。
// M は rom の後ろの @M。無ければ --frames と同じ。音の試験 ROM は 200 フレーム目まで鳴らないので、鳴っている区間は @400 で数える。
// --fail-over N: どれかの ROM で B の命令数が A より N% を超えて多ければ exit 1。
// --alloc-slack N: どれかの ROM で B の確保量が A より N バイト/フレームを超えて多ければ exit 1。
#load "refs.fsx"

open System
open System.IO
open System.Text.RegularExpressions
open Common
open Refs

type Row =
    { Key: string
      Instr: float
      Alloc: float
      Hash: string }

let usage =
    "使い方: dotnet fsi tools/bench/instr.fsx <refA> <refB> [--frames N] [--fail-over N] [--alloc-slack N] [rom[@M] ...]"

let sounding =
    [ "square"; "triangle"; "noise" ]
    |> List.map (fun name -> Path.Combine(root, $"samples/test-roms/apu_mixer/{name}.nes"), 400)

let startOf (fallback: int) (rom: string) =
    let m = Regex.Match(rom, @"\A(.+)@([0-9]+)\z")

    if m.Success then
        m.Groups[1].Value, whole "@ の後ろのフレーム数" 1 m.Groups[2].Value
    else
        rom, fallback

// 打ち間違いで終わらない計測を始めないための上限。cachegrind は 1000 フレームに 8 秒ほどかかる
let lastFrame = 10000

let cpuCyclesPerFrame = 29781.0

let hasValgrind () =
    try
        let code, _, _ = capture "valgrind" [ "--version" ]
        code = 0
    with :? ComponentModel.Win32Exception ->
        false

let instructions (bin: string) (rom: string) (frames: int) =
    let name = Path.GetFileName rom

    let code, out, err =
        capture
            "valgrind"
            [ "--tool=cachegrind"
              "--cache-sim=no"
              "--cachegrind-out-file=/dev/null"
              bin
              "--count"
              string frames
              rom ]

    let m = Regex.Match(err, @"I\s+refs:\s+([0-9,]+)")

    if code <> 0 || not m.Success then
        failwith $"cachegrind が数えられなかった: {name}（exit {code}）\n{err}"

    // 頼んだフレーム数を回していなければ、差は 1 フレームの命令数にならない
    match out.Trim().Split '\t' with
    | [| got; count; hash |] when got = Path.GetFileNameWithoutExtension rom && count = string frames ->
        num $"{name} の I refs" (m.Groups[1].Value.Replace(",", "")), hash
    | _ -> failwith $"{name} を {frames} フレーム回した行が出ていない:\n{out}"

main (fun () ->
    let opts, rest = arguments [] [ "--frames"; "--fail-over"; "--alloc-slack" ]

    match rest with
    | refA :: refB :: roms when OperatingSystem.IsLinux() && hasValgrind () ->
        let frames = intOption "--frames" 1 200 opts

        let limit name =
            opts |> Map.tryFind name |> Option.map (num name)

        let failOver, allocSlack = limit "--fail-over", limit "--alloc-slack"

        let wanted =
            match roms with
            | [] -> List.map (startOf frames) (romsOr []) @ sounding
            | _ -> List.map (startOf frames) roms

        let targets = List.zip (romsOr (List.map fst wanted)) (List.map snd wanted)

        for rom, start in targets do
            if int64 start + int64 frames > int64 lastFrame then
                failwith $"{Path.GetFileName rom}: {start} から {frames} フレームは、上限の {lastFrame} フレーム目を超える"

        let measure (v: Version) =
            targets
            |> List.mapi (fun i (rom, start) ->
                eprintfn $"-- {v.Ref}: {Path.GetFileName rom}"
                let one, _ = instructions v.Bin rom start
                let two, hash = instructions v.Bin rom (start + frames)

                let c =
                    benchRows v "run" [ "--frames"; "500"; "--chunk"; "500"; "--warmup"; "100" ] [ "" ] rom
                    |> List.head

                { Key = $"{i + 1}:{c[2]}（{start + 1}〜{start + frames}）"
                  Instr = positive $"{c[2]} の命令数の差" (two - one) / float frames
                  Alloc = num $"{c[2]} の確保量" c[6]
                  Hash = c[8] + c[9] + hash })

        withBuilds true refA refB (fun a b ->
            let rows = List.zip (measure a) (measure b)

            printfn
                $"A = {a.Ref}（{a.Sha}）  B = {b.Ref}（{b.Sha}）  runtime = aot  frames = {frames}（カッコの中は、命令数を数えたフレーム）"

            printfn "rom\tA命令/f\tB命令/f\t差%%\tA命令/CPUサイクル\tB命令/CPUサイクル\tA確保B/f\tB確保B/f\t出力"
            let text (format: string) (v: float) = v.ToString(format, inv)

            let fails =
                rows
                |> List.collect (fun (x, y) ->
                    let d = percent x.Instr y.Instr
                    let grown = y.Alloc - x.Alloc

                    printfn
                        "%s"
                        (String.Join(
                            "\t",
                            [ x.Key
                              text "N0" x.Instr
                              text "N0" y.Instr
                              text "F2" d
                              text "F1" (x.Instr / cpuCyclesPerFrame)
                              text "F1" (y.Instr / cpuCyclesPerFrame)
                              x.Alloc.ToString inv
                              y.Alloc.ToString inv
                              (if x.Hash = y.Hash then "同じ" else "違う") ]
                        ))

                    [ if failOver |> Option.exists (fun limit -> d > limit) then
                          $"""{x.Key} 命令数 +{text "F2" d}%%"""
                      if allocSlack |> Option.exists (fun limit -> grown > limit) then
                          $"""{x.Key} 確保 +{text "F1" grown} B/f""" ])

            if rows |> List.exists (fun (x, y) -> x.Hash <> y.Hash) then
                printfn "出力が違う ROM がある。数の比較の前に、振る舞いが変わっていないかを見る"

            if fails.IsEmpty then
                0
            else
                printfn $"""門を越えた: {String.Join(", ", fails)}"""
                1)
    | _ :: _ :: _ ->
        eprintfn "cachegrind は Linux で回す。valgrind も要る（apt-get install valgrind）"
        2
    | _ ->
        eprintfn "%s" usage
        2)
