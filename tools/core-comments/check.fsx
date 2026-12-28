// src/FsNes.Core に // と (* *) のコメントが無いかを見る。
// 使い方: dotnet fsi tools/core-comments/check.fsx [見るフォルダ]
// 文字列の中の // や演算子の (*) はコメントに数えない。字句処理は scan.fsx、その試験は test.fsx。
#load "../common.fsx"
#load "scan.fsx"

open System
open System.IO
open Common

let rec sources (dir: string) =
    [ yield!
          Directory.GetFiles dir
          |> Array.filter (fun f -> List.contains (Path.GetExtension f) [ ".fs"; ".fsi"; ".fsx" ])
          |> Array.sort

      for d in Directory.GetDirectories dir |> Array.sort do
          if not (List.contains (Path.GetFileName d) [ "bin"; "obj" ]) then
              yield! sources d ]

main (fun () ->
    let core =
        match arguments [] [] with
        | _, [] -> Path.Combine(root, "src", "FsNes.Core")
        | _, [ dir ] -> Path.GetFullPath dir
        | _ -> failwith "見るフォルダは 1 つだけ渡す"

    let files = sources core

    if files.IsEmpty then
        failwith $"NG   {core} に .fs が 1 本も無い"

    let hits =
        [ for f in files do
              let src = File.ReadAllText f

              for a, b in Scan.comments src do
                  let line = 1 + (src.AsSpan(0, a).Count '\n')
                  let head = src.Substring(a, min (b - a) 60).Split('\n')[0]
                  $"NG   {Path.GetRelativePath(root, f).Replace('\\', '/')}:{line} {head}" ]

    if hits.IsEmpty then
        printfn $"ok   src/FsNes.Core の {files.Length} ファイルにコメントは無い"
        0
    else
        for h in hits do
            printfn "%s" h

        printfn $"\nsrc/FsNes.Core にコメントが {hits.Length} 個（Core にはコメントを書かない）"
        1)
