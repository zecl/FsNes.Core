// seven-zip.fsx の試験。ROM は使わない。使い方: dotnet fsi .github/scripts/ci/test-seven-zip.fsx
#load "../../../tools/common.fsx"
#load "seven-zip.fsx"

open System
open System.IO
open Common

let files =
    [ "dir/a.nes", Array.append "NES\026"B [| 0uy .. 59uy |]
      "b.txt", "text"B
      "dir/b.nes", Array.append "NES\026"B (Array.create 90 (byte 'b')) ]

// files を 1 つの塊に固めた 7z。Python の lzma で作った
let lzma1 = // 見出しも LZMA で固めてある
    [ "N3q8ryccAAQxtZADsAAAAAAAAAAgAAAAAAAAAHE4QnIAJxFGqMViBcfp8ljR9snEZ5HZ/l8Aup0O8TTcbQY1lnPL"
      "ty/KnnCQkcEJ4PWLi9KoG0oAAma88jUysqDsGbVUhBUTqYsa8GMXQVv//gToAAAAgTMHrg/SwW/9QMCQ00PE4fno"
      "sAu83n0U5OizKcQmN+JHvOLSYqnbh37Q1umiQ8BO0zQq0q2nijWg7yTlzwn1G3NYeMHO2lNC9cZtvn+KK/iJjviH"
      "67niBf//89xUABcGUAEJYAAHCwEAASMDAQEFXQAAAQAMbAoBb9VlSQAA" ]

let lzma2 =
    [ "N3q8ryccAAQPzLIkUgAAAAAAAABmAAAAAAAAAAJmRNTgAKEASl0AJxFGqMViBcfp8ljR9snEZ5HZ/l8Aup0O8TTc"
      "bQY1lnPLty/KnnCQkcEJ4PWLi9KoG0oAAma88jUysqDsGbVUhBUTqYsa8F8gIAAAAQQGAAEJUgAHCwEAASEhAQgM"
      "gKIACA0DCUAECgFVTCwqx6eLOxw8L34AAAUDETUAZABpAHIALwBhAC4AbgBlAHMAAABiAC4AdAB4AHQAAABkAGkA"
      "cgAvAGIALgBuAGUAcwAAAAAA" ]

let archive (lines: string list) =
    Convert.FromBase64String(String.Concat lines)

/// 読めたら中身、断られたら None
let read (data: byte[]) =
    try
        Some(SevenZipReader.entries data)
    with _ ->
        None

let flip (data: byte[]) (at: int) (bit: int) =
    let copy = Array.copy data
    copy[at] <- copy[at] ^^^ (1uy <<< bit)
    copy

let flips (from: int) (until: int) =
    [ for at in from .. until - 1 do
          for bit in 0..7 -> at, bit ]

let withFolder (body: string -> 'a) =
    let dir = Directory.CreateTempSubdirectory "seven-zip-"

    try
        body dir.FullName
    finally
        dir.Delete true

let extract (data: byte[]) (dir: string) =
    let path, dest = Path.Combine(dir, "a.7z"), Path.Combine(dir, "out")
    File.WriteAllBytes(path, data)

    let count =
        try
            Some(SevenZipReader.extract path dest)
        with _ ->
            None

    let written =
        if Directory.Exists dest then
            [ for f in Directory.GetFiles dest |> Array.sort -> Path.GetFileName f, File.ReadAllBytes f ]
        else
            []

    count, written

let overlap (names: string list) (dir: string) =
    let dest = Path.Combine(dir, "out")

    try
        SevenZipReader.writeFlat dest [ for name in names -> name, "NES"B ]
        false
    with _ ->
        not (Directory.Exists dest)

let cases =
    [ "フォルダを外すと名前が重なるなら、何も書かずに断る",
      (fun () ->
          withFolder (overlap [ "a/x.nes"; "b/x.nes" ])
          && withFolder (overlap [ "x.nes"; "X.NES" ]))

      for name, lines in [ "LZMA1", lzma1; "LZMA2", lzma2 ] do
          let data = archive lines
          let minorVersion = 7

          $"{name}: 全部読める", (fun () -> read data = Some files)

          $"{name}: 途中で切れていれば断る",
          (fun () -> Seq.forall (fun n -> (read data[.. n - 1]).IsNone) [ 0 .. data.Length - 1 ])

          $"{name}: 頭の 32 バイトが壊れていれば断る",
          (fun () ->
              flips 0 32
              |> List.forall (fun (at, bit) -> at = minorVersion || (read (flip data at bit)).IsNone))

          $"{name}: 壊れた書庫から違う中身を返さない",
          (fun () ->
              flips 32 data.Length
              |> List.forall (fun (at, bit) ->
                  match read (flip data at bit) with
                  | None -> true
                  | got -> got = Some files))

          $"{name}: .nes だけを、フォルダを外して書く",
          (fun () -> withFolder (extract data) = (Some 2, [ "a.nes", snd files[0]; "b.nes", snd files[2] ]))

          $"{name}: 壊れていれば何も書かない", (fun () -> withFolder (extract (flip data 8 0)) = (None, [])) ]

main (fun () ->
    let fails =
        [ for name, ok in cases do
              if not (ok ()) then
                  name ]

    for name in fails do
        eprintfn $"NG   {name}"

    printfn $"{cases.Length - fails.Length} / {cases.Length} 件 合格"
    if fails.IsEmpty then 0 else 1)
