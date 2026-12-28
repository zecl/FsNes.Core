module FsNes.Core.Tests.Unit.Support.TestRomPathsTests

open System
open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core.Tests.Support

let private withTree (f: string -> unit) =
    let dir =
        Path.Combine(Path.GetTempPath(), "fsnes-root-" + Guid.NewGuid().ToString("N"))

    Directory.CreateDirectory(Path.Combine(dir, "src", "Tests", "bin")) |> ignore

    try
        f dir
    finally
        Directory.Delete(dir, true)

[<Theory>]
[<InlineData("AnotherRepo.slnx")>]
[<InlineData("FsNes.Core.slnx")>]
[<InlineData("Other.sln")>]
let ``ルートは名前を問わず .slnx か .sln のある最初の親`` (marker: string) =
    withTree (fun dir ->
        File.WriteAllText(Path.Combine(dir, marker), "")
        let start = DirectoryInfo(Path.Combine(dir, "src", "Tests", "bin"))
        TestRomPaths.rootFrom start |> should equal (DirectoryInfo(dir).FullName))

[<Fact>]
let ``途中に sln のあるフォルダがあれば、そこで止まる`` () =
    withTree (fun dir ->
        File.WriteAllText(Path.Combine(dir, "a.slnx"), "")
        File.WriteAllText(Path.Combine(dir, "src", "b.sln"), "")
        let start = DirectoryInfo(Path.Combine(dir, "src", "Tests", "bin"))

        TestRomPaths.rootFrom start
        |> should equal (DirectoryInfo(Path.Combine(dir, "src")).FullName))

[<Fact>]
let ``置き場は環境変数が空ならルートの samples/test-roms、立っていればそれ`` () =
    let root () = Path.Combine("C:", "repo")

    TestRomPaths.romsDirFrom "" root
    |> should equal (Path.Combine("C:", "repo", "samples", "test-roms"))

    TestRomPaths.romsDirFrom "D:/roms" root |> should equal "D:/roms"

[<Fact>]
let ``環境変数の置き場では、ルートを探さない`` () =
    TestRomPaths.romsDirFrom "D:/roms" (fun () -> failwith "探さない")
    |> should equal "D:/roms"
