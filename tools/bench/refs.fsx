// ab.fsx と instr.fsx の共通の処理。2 つの ref を一時フォルダに出してベンチを焼き、終わったら片付ける
#load "../common.fsx"

open System
open System.Globalization
open System.IO
open System.Runtime.InteropServices
open System.Text.RegularExpressions
open Common

type Version =
    { Ref: string
      Sha: string
      Bin: string }

let inv = CultureInfo.InvariantCulture

// 空や数でない欄を黙って NaN や 0 にすると、門が素通りする
let num (what: string) (s: string) =
    let v =
        if Regex.IsMatch(s, @"\A-?[0-9]+(\.[0-9]+)?\z") then
            Double.Parse(s, inv)
        else
            nan

    if Double.IsFinite v then
        v
    else
        failwith $"{what} が数でない: \"{s}\""

// 0 以下の時間や命令数で割ると、差が NaN や逆の向きになって門が素通りする
let positive (what: string) (v: float) =
    if v > 0.0 then
        v
    else
        failwith $"{what} が正の数でない: {v.ToString inv}"

let whole (what: string) (least: int) (s: string) =
    match Int32.TryParse(s, NumberStyles.AllowLeadingSign, inv) with
    | true, v when v >= least -> v
    | _ -> failwith $"{what} は {least} 以上の整数にする: \"{s}\""

let intOption (name: string) (least: int) (fallback: int) (opts: Map<string, string>) =
    opts
    |> Map.tryFind name
    |> Option.map (whole name least)
    |> Option.defaultValue fallback

let percent (a: float) (b: float) = 100.0 * (b - a) / a

let romsOr (roms: string list) =
    let list =
        match roms with
        | [] ->
            [ "samples/test-roms/nestest.nes"
              "samples/test-roms/instr_test_v5/all_instrs.nes"
              "samples/test-roms/mmc3_test/4-scanline_timing.nes"
              "samples/test-roms/apu_mixer/dmc.nes" ]
            |> List.map (fun p -> Path.Combine(root, p))
        | _ -> List.map Path.GetFullPath roms

    match List.filter (File.Exists >> not) list with
    | [] -> list
    | missing ->
        failwith
            $"""ROM が無い: {String.Join(", ", missing)}（dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full で揃う）"""

let private rid =
    let arch =
        if RuntimeInformation.OSArchitecture = Architecture.Arm64 then
            "arm64"
        else
            "x64"

    if OperatingSystem.IsWindows() then "win-x64"
    elif OperatingSystem.IsMacOS() then $"osx-{arch}"
    else $"linux-{arch}"

let private exe =
    if OperatingSystem.IsWindows() then
        "fsnes-bench.exe"
    else
        "fsnes-bench"

let rec private copy (source: string) (target: string) =
    Directory.CreateDirectory target |> ignore

    for f in Directory.GetFiles source do
        File.Copy(f, Path.Combine(target, Path.GetFileName f), true)

    for d in Directory.GetDirectories source do
        let name = Path.GetFileName d

        if name <> "bin" && name <> "obj" then
            copy d (Path.Combine(target, name))

let private build (work: string) (aot: bool) (tree: string) (ref: string) (sha: string) =
    copy (Path.Combine(root, "src/FsNes.Core.Bench")) (Path.Combine(tree, "src/FsNes.Core.Bench"))
    let out = Path.Combine(work, "out-" + Path.GetFileName tree)
    eprintfn $"""== {ref}（{sha}）を{if aot then " NativeAOT で" else ""}焼く"""

    let log =
        output
            "dotnet"
            [ "publish"
              Path.Combine(tree, "src/FsNes.Core.Bench")
              "-c"
              "Release"
              "-v"
              "q"
              "-o"
              out
              if aot then
                  "-r"
                  rid
                  "-p:PublishAot=true" ]

    if log <> "" then
        eprintfn "%s" log

    { Ref = ref
      Sha = sha
      Bin = Path.Combine(out, exe) }

/// ROM 1 本を測った行の欄。names は ROM の名前の後ろに付く字で、その並びとラベルのとおりに行が揃っていなければ止める
let benchRows (v: Version) (label: string) (args: string list) (names: string list) (rom: string) =
    let out = output v.Bin ("--label" :: label :: args @ [ rom ])

    let rows =
        out.Split '\n'
        |> Array.skip 1
        |> Array.map _.TrimEnd().Split('\t')
        |> List.ofArray

    let want =
        names |> List.map (fun n -> label, Path.GetFileNameWithoutExtension rom + n)

    if
        rows |> List.forall (fun c -> c.Length = 11)
        && rows |> List.map (fun c -> c[0], c[2]) = want
    then
        rows
    else
        failwith $"{v.Ref} の {Path.GetFileName rom} の測った行が揃っていない:\n{out}"

let withBuilds (aot: bool) (refA: string) (refB: string) (body: Version -> Version -> int) =
    let work = Directory.CreateTempSubdirectory("fsnes-bench-").FullName
    let trees = Collections.Generic.List<string>()

    let checkout (ref: string) (name: string) =
        let sha = gitOut root [ "rev-parse"; "--short"; ref ]
        let tree = Path.Combine(work, name)
        gitOut root [ "worktree"; "add"; "--detach"; tree; sha ] |> ignore
        trees.Add tree
        build work aot tree ref sha

    let result =
        try
            Ok(body (checkout refA "a") (checkout refB "b"))
        with e ->
            Error e.Message

    // 片付けの 1 つが失敗しても残りを続け、元の失敗と並べて出す
    let attempt (what: string) (action: unit -> unit) =
        try
            action ()
            []
        with e ->
            [ $"片付けの失敗（{what}）: {e.Message}" ]

    let left =
        [ for t in trees do
              yield! attempt t (fun () -> gitOut root [ "worktree"; "remove"; "--force"; t ] |> ignore)

          yield! attempt work (fun () -> Directory.Delete(work, true)) ]

    match result, left with
    | Ok code, [] -> code
    | Ok _, _ -> failwith (String.Join("\n", left))
    | Error e, _ -> failwith (String.Join("\n", e :: left))
