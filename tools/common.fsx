open System
open System.Diagnostics
open System.IO
open System.Text
open System.Xml.Linq

Console.OutputEncoding <- UTF8Encoding false

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, ".."))

// 標準入力は閉じて渡す。開いたままだと、入力待ちで止まることがある
let private start (file: string) (args: string list) (capture: bool) =
    let info =
        ProcessStartInfo(file, args, UseShellExecute = false, RedirectStandardInput = true)

    if capture then
        info.RedirectStandardOutput <- true
        info.RedirectStandardError <- true
        info.StandardOutputEncoding <- Encoding.UTF8
        info.StandardErrorEncoding <- Encoding.UTF8

    let p = Process.Start info
    p.StandardInput.Close()
    p

let private describe (file: string) (args: string list) (code: int) =
    $"""{file} {String.Join(" ", args)} が落ちた（exit {code}）"""

let exitCode (file: string) (args: string list) =
    use p = start file args false
    p.WaitForExit()
    p.ExitCode

let run (file: string) (args: string list) =
    let code = exitCode file args

    if code <> 0 then
        failwith (describe file args code)

let capture (file: string) (args: string list) =
    use p = start file args true
    let err = p.StandardError.ReadToEndAsync()
    let out = p.StandardOutput.ReadToEnd()
    p.WaitForExit()
    p.ExitCode, out, err.Result

let output (file: string) (args: string list) =
    match capture file args with
    | 0, out, _ -> out.TrimEnd()
    | code, out, err -> failwith $"{describe file args code}\n{out}{err}"

let git (dir: string) (args: string list) = run "git" ("-C" :: dir :: args)
let gitOut (dir: string) (args: string list) = output "git" ("-C" :: dir :: args)

let versionOf (props: string) =
    XDocument.Parse(props).Root.Elements(XName.Get "PropertyGroup")
    |> Seq.collect (fun g -> g.Elements(XName.Get "Version"))
    |> Seq.tryHead
    |> Option.map _.Value
    |> Option.filter (String.IsNullOrEmpty >> not)
    |> Option.defaultWith (fun () -> failwith "Directory.Build.props に <Version> が無い")

/// 値の無い引数・値のある引数・残りの引数に分ける
let arguments (flags: string list) (valued: string list) =
    let rec parse (opts, rest) args =
        match args with
        | [] -> opts, List.rev rest
        | a :: tail when List.contains a flags -> parse (Map.add a "" opts, rest) tail
        | a :: v :: tail when List.contains a valued -> parse (Map.add a v opts, rest) tail
        | (a: string) :: _ when a.StartsWith "--" -> failwith $"知らない引数か、値が無い: {a}"
        | a :: tail -> parse (opts, a :: rest) tail

    parse (Map.empty, []) (List.tail (List.ofArray fsi.CommandLineArgs))

let options (flags: string list) (valued: string list) =
    match arguments flags valued with
    | opts, [] -> opts
    | _, a :: _ -> failwith $"知らない引数: {a}"

let main (body: unit -> int) =
    exit (
        try
            body ()
        with e ->
            eprintfn "%s" e.Message
            1
    )
