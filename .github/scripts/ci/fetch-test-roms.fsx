// 試験 ROM を取る。一覧は test-roms.fs。
//
// 使い方:
//   dotnet fsi .github/scripts/ci/fetch-test-roms.fsx                  # 全部
//   dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest
//   dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --dest samples/test-roms --suite full
//
// FSNES_TEST_ROMS_CACHE を立てると、まずそこに取ってから dest へ写す。2 回目からはネットワークが要らない。
// 立てなければ dest に直に取る。
#load "../../../tools/common.fsx"
#load "test-roms.fs"
#load "seven-zip.fsx"

open System
open System.IO
open System.IO.Compression
open System.Security.Cryptography
open Common
open TestRoms

let env (name: string) =
    match Environment.GetEnvironmentVariable name with
    | null
    | "" -> None
    | v -> Some v

let cache = env "FSNES_TEST_ROMS_CACHE"
let mutable hits = 0
let mutable misses = 0

let hasSha (sha: string) (path: string) =
    File.Exists path
    && Convert.ToHexStringLower(SHA256.HashData(File.ReadAllBytes path)) = sha

let folderOf (path: string) =
    match Path.GetDirectoryName path with
    | null
    | "" -> ()
    | dir -> Directory.CreateDirectory dir |> ignore

/// 隣の別の名前に取り、確かめてから使う。途中で切れたものや違うものを path に残さない
let download (rel: string) (url: string) (sha: string) (path: string) (keep: string -> unit) =
    misses <- misses + 1
    printfn $"  DL  {rel}"
    folderOf path
    let part = $"{path}.{Path.GetRandomFileName()}"

    try
        run "curl" [ "-fsSL"; "--retry"; "3"; "--retry-delay"; "1"; "-o"; part; url ]

        if not (hasSha sha part) then
            failwith $"sha256 が違う: {url}"

        keep part
    finally
        File.Delete part

let fetchFile (dest: string) (rel: string) (url: string) (sha: string) =
    let target = Path.Combine(dest, rel)
    let path = Path.Combine(defaultArg cache dest, rel)

    if hasSha sha path then
        hits <- hits + 1
    else
        download rel url sha path (fun part -> File.Move(part, path, true))

    if cache.IsSome then
        folderOf target
        File.Copy(path, target, true)

/// 書庫は、キャッシュがあればそこに残す。無ければ広げたあとに消す
let fetchArchive (dest: string) (dir: string) (kind: string) (url: string) (sha: string) (extract: string -> unit) =
    let path = Path.Combine(defaultArg cache dest, $"{dir}.{kind}")

    if cache.IsSome && hasSha sha path then
        hits <- hits + 1
        extract path
    elif cache.IsSome then
        download $"{dir}/" url sha path (fun part -> File.Move(part, path, true))
        extract path
    else
        download $"{dir}/" url sha path extract

/// zip の folders の中の .nes を dest に並べる。全部読めてから書き出す
let unzip (folders: string list) (dest: string) (archive: string) =
    use zip = ZipFile.OpenRead archive

    let roms =
        [ for e in zip.Entries do
              let folder = e.FullName.Split('/')[0]

              if
                  e.FullName.EndsWith(".nes", StringComparison.Ordinal)
                  && List.contains folder folders
              then
                  use body = new MemoryStream()
                  use source = e.Open()
                  source.CopyTo body
                  let body = body.ToArray()

                  if SevenZipReader.crc32 body <> e.Crc32 then
                      failwith $"zip の CRC が合わない: {e.FullName}"

                  folder, (e.FullName, body) ]

    match List.except (List.map fst roms) folders with
    | [] -> ()
    | missing -> failwith $"""zip に .nes が無い: {String.Join(", ", missing)}"""

    SevenZipReader.writeFlat dest (List.map snd roms)
    printfn $"  zip {roms.Length} 本"

let fetch (dest: string) (source: Source) =
    match source with
    | Pinned(rel, url, sha) -> fetchFile dest rel url sha
    | SevenZip(dir, url, sha) ->
        fetchArchive dest dir "7z" url sha (fun archive ->
            printfn $"  7z  {SevenZipReader.extract archive (Path.Combine(dest, dir))} 本")
    | Zip(dir, url, sha, folders) -> fetchArchive dest dir "zip" url sha (unzip folders (Path.Combine(dest, dir)))

main (fun () ->
    let opts = options [] [ "--dest"; "--suite" ]
    let dest = opts |> Map.tryFind "--dest" |> Option.defaultValue "samples/test-roms"
    let suite = opts |> Map.tryFind "--suite" |> Option.defaultValue "full"

    let roms =
        match suite with
        | "nestest" -> nestest
        | "full" -> full
        | _ -> failwith $"知らない組: {suite}（nestest か full）"

    printfn $"""==> fetch-test-roms suite={suite} dest={dest} cache={defaultArg cache "<none>"}"""
    Directory.CreateDirectory dest |> ignore
    List.iter (fetch dest) roms
    printfn $"==> done hits={hits} misses={misses}"
    0)
