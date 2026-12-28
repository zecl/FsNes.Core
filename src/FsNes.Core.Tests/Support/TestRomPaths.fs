module FsNes.Core.Tests.Support.TestRomPaths

open System.IO

/// 置き場を替える環境変数。立っていればそのフォルダを samples/test-roms の代わりに使う
[<Literal>]
let RomsDirEnvVar = "FSNES_TEST_ROMS"

/// d がリポジトリのルートか。.slnx か .sln を持つ（名前は repo ごとに違うので見ない）
let isRoot (d: DirectoryInfo) : bool =
    d.EnumerateFiles("*.slnx").GetEnumerator().MoveNext()
    || d.EnumerateFiles("*.sln").GetEnumerator().MoveNext()

/// リポジトリルートを探す。start から親へ上り、目印のあるディレクトリの絶対パスを返す
let rootFrom (start: DirectoryInfo) : string =
    let rec find (d: DirectoryInfo) =
        if isRoot d then
            d.FullName
        else
            match d.Parent with
            | null -> failwith "リポジトリルート（.slnx か .sln のあるフォルダ）が見つかりません"
            | parent -> find parent

    find start

/// カレントディレクトリから上ったリポジトリルート
let repoRoot () : string =
    rootFrom (DirectoryInfo(Directory.GetCurrentDirectory()))

/// テスト ROM の置き場。env が空でなければそれ、空ならルートの samples/test-roms
let romsDirFrom (env: string) (root: unit -> string) : string =
    if System.String.IsNullOrEmpty env then
        Path.Combine(root (), "samples", "test-roms")
    else
        env

/// テスト ROM の置き場（FSNES_TEST_ROMS が立っていればそれ）
let romsDir () : string =
    let env =
        match System.Environment.GetEnvironmentVariable RomsDirEnvVar with
        | null -> ""
        | v -> v

    romsDirFrom env repoRoot

/// 置き場からの相対パス（nestest.nes のように置き場の直下にあるものも）
let rom (relPath: string) : string = Path.Combine(romsDir (), relPath)

/// 置き場のスイートに属する ROM/ログのパスを組み立てる（&lt;置き場&gt;/&lt;suite&gt;/&lt;filename&gt;）
let romPath (suite: string) (filename: string) : string =
    Path.Combine(romsDir (), suite, filename)
