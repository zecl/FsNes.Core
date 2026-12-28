module FsNes.Core.Tests.Integration.TestRomPresenceTests

open System
open System.IO
open Xunit
open FsNes.Core.Tests.Support
open TestRoms

// ROM が無いと、RomFact の試験はローカルでは Skipped、CI では ROM を開けずに落ちる。何が欠けているかはここでまとめて出す。
// 見る ROM は、取るスクリプトと同じ一覧（.github/scripts/ci/test-roms.fs）。一覧に無い ROM と、iNES の頭の 4 バイトより後ろは見ない。

let private inesMagic = "NES\026"B

let private magicOf (path: string) =
    use fs = File.OpenRead path
    let buf = Array.zeroCreate<byte> inesMagic.Length
    let n = fs.ReadAtLeast(buf, buf.Length, false)
    Array.truncate n buf

let private problemOf (root: string) (rel: string) =
    let path = Path.Combine(root, rel)

    if not (File.Exists path) then
        Some $"{rel}: 無い"
    elif rel.EndsWith ".nes" && magicOf path <> inesMagic then
        Some $"{rel}: iNES の頭でない（先頭 4 バイト = {Convert.ToHexString(magicOf path)}）"
    else
        None

let private problemsOf (root: string) (source: Source) =
    match source with
    | Pinned(rel, _, _) -> Option.toList (problemOf root rel)
    | SevenZip(dir, _, _)
    | Zip(dir, _, _, _) ->
        let folder = Path.Combine(root, dir)

        let roms =
            if Directory.Exists folder then
                Directory.GetFiles(folder, "*.nes")
            else
                [||]

        if Array.isEmpty roms then
            [ $"{dir}/: .nes が 1 本も無い" ]
        else
            roms
            |> List.ofArray
            |> List.choose (fun rom -> problemOf root $"{dir}/{Path.GetFileName rom}")

[<Fact; Trait("Category", "Rom")>]
let ``rom-tests が要求する ROM が実在する`` () =
    let root = Path.Combine(TestRomPaths.repoRoot (), "samples", "test-roms")
    let problems = full |> List.collect (problemsOf root)

    Assert.True(
        problems.IsEmpty,
        "ROM が揃っていない。dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full で揃う\n"
        + String.Join("\n", problems)
    )
