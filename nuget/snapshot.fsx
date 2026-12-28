// この repo の main の木を、公開先の repo の main に 1 コミットで写す。
// 公開先の追跡しているファイルを全部消してから写すので、この repo で消したファイルは公開先からも消える。
// Git が無視するファイルが公開先にあっても止まる。上書きで消えたり、.gitignore が変わって公開されたりするため。
// 既定では commit までで止める。
// 使い方: dotnet fsi nuget/snapshot.fsx --target <公開先> [--push]
#load "../tools/common.fsx"

open System
open System.IO
open Common

main (fun () ->
    let opts = options [ "--push" ] [ "--target" ]

    let target =
        match Map.tryFind "--target" opts with
        | Some t -> Path.GetFullPath t
        | None -> failwith "--target <公開先> が要る"

    git root [ "fetch"; "-q"; "origin"; "main" ]
    let local = gitOut root [ "rev-parse"; "main" ]
    let remote = gitOut root [ "rev-parse"; "origin/main" ]

    if local <> remote then
        failwith $"この repo の main（{local}）が origin/main（{remote}）と違う"

    let version = versionOf (gitOut root [ "show"; $"{local}:Directory.Build.props" ])

    if not (Path.Exists(Path.Combine(target, ".git"))) then
        failwith $"{target} は git の repo ではない"

    let dirty =
        gitOut target [ "status"; "--porcelain"; "--untracked-files=all"; "--ignored" ]

    if dirty <> "" then
        failwith $"公開先の作業ツリーがきれいでない:\n{dirty}"

    git target [ "fetch"; "-q"; "origin" ]
    let hasMain = gitOut target [ "ls-remote"; "--heads"; "origin"; "main" ] <> ""

    if hasMain then
        git target [ "switch"; "-q"; "main" ]
        git target [ "merge"; "-q"; "--ff-only"; "origin/main" ]
        let pubLocal = gitOut target [ "rev-parse"; "main" ]
        let pubRemote = gitOut target [ "rev-parse"; "origin/main" ]

        if pubLocal <> pubRemote then
            failwith $"公開先の main（{pubLocal}）が origin/main（{pubRemote}）より進んでいる"

        git target [ "rm"; "-rq"; "." ]
    else
        if gitOut target [ "for-each-ref"; "--format=%(refname)"; "refs/heads/main" ] <> "" then
            failwith "公開先の origin に main が無いのに、手元に main がある"

        git target [ "symbolic-ref"; "HEAD"; "refs/heads/main" ]

    let tar =
        Path.Combine(Path.GetTempPath(), $"fsnes-snapshot-{Environment.ProcessId}.tar")

    try
        try
            git root [ "archive"; "--format=tar"; "-o"; tar; local ]
            run "tar" [ "-x"; "-f"; tar; "-C"; target ]
            git target [ "add"; "-A" ]
            git target [ "commit"; "-q"; "-m"; $"FsNes.Core {version}" ]
        with _ ->
            if hasMain then
                git target [ "reset"; "-q"; "--hard"; "HEAD" ]
            else
                git target [ "read-tree"; "--empty" ]

            git target [ "clean"; "-qfd" ]
            reraise ()
    finally
        File.Delete tar

    let stat = gitOut target [ "show"; "--stat"; "--format=%h %s"; "HEAD" ]
    printfn $"{Array.last (stat.Split '\n')}"

    if opts.ContainsKey "--push" then
        git target [ "push"; "-q"; "origin"; "main" ]
        printfn $"push した: FsNes.Core {version}（{local} から）"
    else
        printfn $"commit まで。見てから git -C {target} push origin main"

    0)
