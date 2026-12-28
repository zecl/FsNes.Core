// release.yml の step の中身。手元では打たない（push と github は本当に公開する）。
// 使い方: dotnet fsi nuget/release.fsx version   タグと版が合うかを見て、版を GITHUB_OUTPUT に書く
//         dotnet fsi nuget/release.fsx push      packages/ の .nupkg を nuget.org へ出す
//         dotnet fsi nuget/release.fsx github    GitHub Release を作り、.nupkg を付ける
#load "../tools/common.fsx"

open System
open System.IO
open Common

let env (name: string) =
    match Environment.GetEnvironmentVariable name with
    | null
    | "" -> failwith $"環境変数 {name} が無い"
    | value -> value

// packages/ は、打った場所の下を見る
let packages () =
    let found =
        if Directory.Exists "packages" then
            Directory.GetFiles(Path.GetFullPath "packages", "*.nupkg")
            |> Array.sort
            |> List.ofArray
        else
            []

    if found.IsEmpty then
        failwith "packages に .nupkg が無い"

    found

let version () =
    let version =
        versionOf (File.ReadAllText(Path.Combine(root, "Directory.Build.props")))

    let tag = env "TAG"

    if $"v{version}" <> tag then
        failwith $"タグ {tag} と Directory.Build.props の版 {version} が合わない"

    File.AppendAllText(env "GITHUB_OUTPUT", $"version={version}\n")
    printfn $"版 {version}"

// common の run は、落ちたときに引数を全部出す。API キーを渡すので使わず、自分の言葉で落とす
let push () =
    let key = env "NUGET_API_KEY"

    for file in packages () do
        let code, out, err =
            capture
                "dotnet"
                ([ "nuget"; "push"; file ]
                 @ [ "--source"; "https://api.nuget.org/v3/index.json" ]
                 @ [ "--api-key"; key; "--skip-duplicate" ])

        printf "%s" out
        eprintf "%s" err

        if code <> 0 then
            failwith $"{Path.GetFileName file} の push が落ちた（exit {code}）"

// 版に - が付く（0.2.0-preview.1 など）ときだけ prerelease の印を付ける
let github () =
    let tag = env "TAG"
    let preview = (env "VERSION").Contains '-'

    run
        "gh"
        ([ "release"; "create"; tag ]
         @ packages ()
         @ [ "--repo"; env "REPO"; "--title"; tag; "--generate-notes" ]
         @ (if preview then [ "--prerelease" ] else []))

main (fun () ->
    match arguments [] [] with
    | _, [ "version" ] -> version ()
    | _, [ "push" ] -> push ()
    | _, [ "github" ] -> github ()
    | _ -> failwith "version・push・github のどれか 1 つを渡す"

    0)
