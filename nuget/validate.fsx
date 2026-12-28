// 焼いたパッケージを dotnet-validate に当て、Source Link と Deterministic の 2 つで合否を決める。
// Compiler Flags は F# のコンパイラが書き込まないので見ない。dotnet-validate はこれで毎回 exit 1 を返すので、その 1 だけを許す。
// Deterministic は GITHUB_ACTIONS=true で焼いたものだけが通る。
// 使い方: dotnet fsi nuget/validate.fsx [--path <.nupkg の置き場>]
#load "../tools/common.fsx"

open System.IO
open System.Text.RegularExpressions
open Common

main (fun () ->
    let path =
        options [] [ "--path" ]
        |> Map.tryFind "--path"
        |> Option.defaultValue (Path.Combine(root, "artifacts/packages"))
        |> Path.GetFullPath

    let packages =
        if Directory.Exists path then
            Directory.GetFiles path
            |> Array.filter (fun f -> Path.GetExtension f = ".nupkg")
            |> Array.sort
        else
            [||]

    if packages.Length = 0 then
        failwith $"{path} に .nupkg が無い（先に nuget/pack.fsx）"

    let mark ok = if ok then "ok" else "NG"

    let passed =
        packages
        |> Array.filter (fun p ->
            let code, out, err =
                capture "dotnet" [ "tool"; "run"; "dotnet-validate"; "package"; "local"; p ]

            let sourceLink = Regex.IsMatch(out, @"•\s*Source Link:\s*✅")
            let deterministic = Regex.IsMatch(out, @"•\s*Deterministic \(dll/exe\):\s*✅")
            printfn $"%-44s{Path.GetFileName p} SourceLink {mark sourceLink}  Deterministic {mark deterministic}"
            let flagsOnly = code = 1 && Regex.IsMatch(out, @"•\s*Compiler Flags:\s*❌")
            let ok = sourceLink && deterministic && (code = 0 || flagsOnly)

            if not ok then
                printfn $"exit {code}\n{out}{err}"

            ok)

    let fails = packages.Length - passed.Length

    if fails > 0 then
        failwith $"{fails} 本が通らなかった"

    printfn $"{packages.Length} 本とも通った"

    0)
