// 2 つの版で ROM を同じ入力で回し、画面と音をフレームごとに比べる。1 本でもズレたら exit 1。
// 使い方: dotnet fsi tools/frame-diff/compare.fsx --base <git ref> --roms <フォルダかファイル> [--head <git ref>] [--frames 3000] [--out <フォルダ>]
#load "../common.fsx"

open System.IO
open Common

let usage =
    "使い方: dotnet fsi tools/frame-diff/compare.fsx --base <git ref> --roms <フォルダかファイル> [--head <git ref>] [--frames 3000] [--out <フォルダ>]"

let rec copy (source: string) (target: string) =
    Directory.CreateDirectory target |> ignore

    for f in Directory.GetFiles source do
        File.Copy(f, Path.Combine(target, Path.GetFileName f), true)

    for d in Directory.GetDirectories source do
        if not (List.contains (Path.GetFileName d) [ "bin"; "obj" ]) then
            copy d (Path.Combine(target, Path.GetFileName d))

main (fun () ->
    let opts = options [] [ "--base"; "--roms"; "--head"; "--frames"; "--out" ]

    match Map.tryFind "--base" opts, Map.tryFind "--roms" opts with
    | Some before, Some roms ->
        let frames = opts |> Map.tryFind "--frames" |> Option.defaultValue "3000"
        let work = Directory.CreateTempSubdirectory("frame-diff-").FullName

        let out =
            opts
            |> Map.tryFind "--out"
            |> Option.defaultValue (Path.Combine(work, "result"))
            |> Path.GetFullPath

        let trees = System.Collections.Generic.List<string>()

        let checkout (name: string) (ref: string) =
            let dir = Path.Combine(work, name)
            git root [ "worktree"; "add"; "--detach"; dir; ref ]
            trees.Add dir
            dir

        let bin name =
            Path.Combine(work, $"bin-{name}", "FrameDiff.dll")

        let record (name: string) (coreRoot: string) =
            let tool = Path.Combine(work, $"tool-{name}")
            copy __SOURCE_DIRECTORY__ tool

            run
                "dotnet"
                [ "build"
                  tool
                  "-c"
                  "Release"
                  "-o"
                  Path.GetDirectoryName(bin name)
                  $"-p:FsNesCoreRoot={coreRoot.Replace('\\', '/')}/"
                  "-nologo"
                  "-v"
                  "q" ]

            let csv = Path.Combine(out, name)
            Directory.CreateDirectory csv |> ignore
            run "dotnet" [ bin name; "record"; Path.GetFullPath roms; csv; frames ]
            csv

        try
            let baseDir = checkout "base" before

            let headDir =
                opts
                |> Map.tryFind "--head"
                |> Option.map (checkout "head")
                |> Option.defaultValue root

            let a = record "before" baseDir
            let b = record "after" headDir
            let code, table, err = capture "dotnet" [ bin "after"; "diff"; a; b ]
            printf "%s" table
            eprintf "%s" err
            printfn $"\nCSV: {out}"
            code
        finally
            for t in trees do
                git root [ "worktree"; "remove"; "--force"; t ]

            if not (opts.ContainsKey "--out") then
                for name in [ "before"; "after" ] do
                    let dir = Path.GetDirectoryName(bin name)

                    if Directory.Exists dir then
                        Directory.Delete(dir, true)
    | _ ->
        eprintfn "%s" usage
        2)
