// FsNes.Core のパッケージを焼いて、出たものが表と 1 対 1 で合うかを見る。
// 使い方: dotnet fsi nuget/pack.fsx [--output <置き場>] [--configuration <構成>]
#load "../tools/common.fsx"

open System
open System.IO
open Common

let packages = [ ("FsNes.Core", "src/FsNes.Core/FsNes.Core.fsproj") ]

main (fun () ->
    let opts = options [] [ "--output"; "--configuration" ]

    let output =
        opts
        |> Map.tryFind "--output"
        |> Option.defaultValue (Path.Combine(root, "artifacts/packages"))
        |> Path.GetFullPath

    let configuration =
        opts |> Map.tryFind "--configuration" |> Option.defaultValue "Release"

    if Directory.Exists output then
        Directory.Delete(output, true)

    Directory.CreateDirectory output |> ignore

    for id, project in packages do
        printfn $"== {id}"

        run
            "dotnet"
            [ "pack"
              Path.Combine(root, project)
              "-c"
              configuration
              "-o"
              output
              "-nologo" ]

    let version =
        versionOf (File.ReadAllText(Path.Combine(root, "Directory.Build.props")))

    let names ext =
        Directory.GetFiles output
        |> Array.filter (fun f -> Path.GetExtension f = ext)
        |> Array.map Path.GetFileNameWithoutExtension
        |> Array.sort
        |> List.ofArray

    let expected = packages |> List.map (fun (id, _) -> $"{id}.{version}") |> List.sort
    let found = names ".nupkg"
    let symbols = names ".snupkg"

    let fails =
        [ "出なかった", List.except found expected
          "表に無いものが出た", List.except expected found
          ".snupkg が無い", List.except symbols expected ]
        |> List.filter (snd >> List.isEmpty >> not)

    printfn ""
    printfn $"版        {version}"
    printfn $"出たもの  {found.Length} 本 / 表 {expected.Length} 本"

    for f in found do
        printfn $"  {f}"

    if not fails.IsEmpty then
        for label, items in fails do
            printfn $"""NG  {label}: {String.Join(", ", items)}"""

        failwith "表と一致しない"

    printfn "表と 1 対 1 で一致"

    0)
