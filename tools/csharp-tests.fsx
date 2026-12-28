// FsNes.Core を焼いたパッケージにして、C# の試験（src/FsNes.Core.CSharp.Tests）から呼ぶ。
// 版は回ごとに替える。同じ版だと NuGet の置き場に残った古いパッケージが使われる
// 使い方: dotnet fsi tools/csharp-tests.fsx
open System
open System.Diagnostics
open System.IO

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, ".."))
let work = Path.Combine(root, "artifacts", "csharp-tests")
let feed = Path.Combine(work, "feed")
let packages = Path.Combine(work, "packages")
let version = sprintf "0.0.0-csharp.%s" (DateTime.UtcNow.ToString "yyyyMMddHHmmss")

let run (args: string list) =
    let psi = ProcessStartInfo("dotnet", args, WorkingDirectory = root)
    use p = Process.Start psi
    p.WaitForExit()

    if p.ExitCode <> 0 then
        eprintfn "dotnet %s が %d で終わった" (String.Join(" ", args)) p.ExitCode
        exit p.ExitCode

if Directory.Exists work then
    Directory.Delete(work, true)

run
    [ "pack"
      "src/FsNes.Core"
      "-c"
      "Release"
      "-o"
      feed
      sprintf "-p:Version=%s" version ]

let project = "src/FsNes.Core.CSharp.Tests"

let props =
    [ sprintf "-p:FsNesCorePackageVersion=%s" version
      sprintf "-p:RestorePackagesPath=%s" packages
      sprintf "-p:RestoreAdditionalProjectSources=%s" feed ]

run ([ "restore"; project ] @ props)
run ([ "test"; project; "--no-restore" ] @ props)
