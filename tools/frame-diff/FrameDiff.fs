module FrameDiff

open System
open System.IO
open FsNes.Core
open FsNes.Core.Emulator

let private fnvOffset = 0xcbf29ce484222325UL
let private fnvPrime = 0x100000001b3UL

let private hashPixels (pixels: uint32[]) =
    let mutable h = fnvOffset

    for p in pixels do
        h <- (h ^^^ uint64 p) * fnvPrime

    h

let private hashSamples (samples: int16[]) =
    let mutable h = fnvOffset

    for s in samples do
        h <- (h ^^^ uint64 (uint16 s)) * fnvPrime

    h

let private mix (x: uint32) =
    let a = (x ^^^ 61u) ^^^ (x >>> 16)
    let b = a * 9u
    let c = b ^^^ (b >>> 4)
    let d = c * 0x27d4eb2du
    d ^^^ (d >>> 15)

// A=0x01 B=0x02 Select=0x04 Start=0x08 Up=0x10 Down=0x20 Left=0x40 Right=0x80
let buttonsAt (frame: int) : byte =
    if frame < 60 then
        0uy
    elif frame < 1800 && frame % 120 < 4 then
        0x08uy
    else
        let r = mix (uint32 (frame / 8))
        let dir = [| 0x10; 0x20; 0x40; 0x80; 0x00; 0x80 |].[int (r % 6u)]
        let ab = int ((r >>> 8) &&& 0x03u)
        byte (dir ||| ab)

let private header (path: string) =
    let b = File.ReadAllBytes path
    let nes2 = b.Length > 8 && (b.[7] &&& 0x0Cuy) = 0x08uy

    let mapper =
        int (b.[6] >>> 4)
        ||| int (b.[7] &&& 0xF0uy)
        ||| (if nes2 then int (b.[8] &&& 0x0Fuy) <<< 8 else 0)

    let sub = if nes2 then string (b.[8] >>> 4) else "-"
    mapper, sub

let private record (romPath: string) (outCsv: string) (frames: int) =
    match NesEmulator.LoadRom romPath with
    | Error e -> eprintfn "skip %s: %A" (Path.GetFileName romPath) e
    | Ok emu ->
        let mapper, sub = header romPath
        let e = emu :> IEmulator
        use w = new StreamWriter(outCsv)
        w.NewLine <- "\n"
        w.WriteLine(sprintf "# mapper=%d submapper=%s frames=%d" mapper sub frames)
        w.WriteLine "frame,video,audio"

        let mutable stopped = None

        for f in 0 .. frames - 1 do
            if stopped.IsNone then
                try
                    e.SetInput(0, buttonsAt f)
                    e.RunFrame()
                    let v = hashPixels e.FrameBuffer
                    let a = hashSamples (e.DrainAudio())
                    w.WriteLine(sprintf "%d,%016x,%016x" f v a)
                with ex ->
                    stopped <- Some ex.Message
                    w.WriteLine(sprintf "%d,error,%s" f (ex.Message.Replace(',', ' ')))

        printfn "%-40s mapper=%-3d sub=%s %s" (Path.GetFileName romPath) mapper sub (defaultArg stopped "ok")

let private roms (input: string) =
    if File.Exists input then
        [| input |]
    else
        Directory.GetFiles(input, "*.nes", SearchOption.AllDirectories) |> Array.sort

let private readCsv (path: string) =
    let lines = File.ReadAllLines path

    let meta =
        lines |> Array.tryFind (fun l -> l.StartsWith "#") |> Option.defaultValue ""

    let rows =
        lines
        |> Array.filter (fun l -> not (l.StartsWith "#") && not (l.StartsWith "frame"))
        |> Array.map (fun l -> l.Split ',')

    meta, rows

let private diff (dirA: string) (dirB: string) =
    let names =
        Directory.GetFiles(dirA, "*.csv")
        |> Array.map Path.GetFileName
        |> Array.filter (fun n -> File.Exists(Path.Combine(dirB, n)))
        |> Array.sort

    let mutable changed = 0
    printfn "| ROM | mapper | 画面が最初にズレたフレーム | 音が最初にズレたフレーム | ズレたフレーム数 |"
    printfn "|---|---|---|---|---|"

    for n in names do
        let meta, a = readCsv (Path.Combine(dirA, n))
        let _, b = readCsv (Path.Combine(dirB, n))
        let len = min a.Length b.Length

        let firstWhere col =
            seq { 0 .. len - 1 } |> Seq.tryFind (fun i -> a.[i].[col] <> b.[i].[col])

        let video = firstWhere 1
        let audio = firstWhere 2

        let count =
            seq { 0 .. len - 1 }
            |> Seq.filter (fun i -> a.[i].[1] <> b.[i].[1] || a.[i].[2] <> b.[i].[2])
            |> Seq.length

        let show =
            function
            | Some i -> a.[i].[0]
            | None -> "-"

        let lenNote =
            if a.Length <> b.Length then
                sprintf "（行数 %d / %d）" a.Length b.Length
            else
                ""

        if video.IsSome || audio.IsSome || a.Length <> b.Length then
            changed <- changed + 1

        printfn
            "| %s | %s | %s | %s | %d%s |"
            (Path.GetFileNameWithoutExtension n)
            (meta.Replace("# ", ""))
            (show video)
            (show audio)
            count
            lenNote

    printfn ""
    printfn "%d 本中 %d 本でズレた" names.Length changed
    if changed > 0 then 1 else 0

[<EntryPoint>]
let main argv =
    match argv |> List.ofArray with
    | "record" :: input :: outDir :: rest ->
        let frames =
            match rest with
            | [ n ] -> int n
            | _ -> 3000

        Directory.CreateDirectory outDir |> ignore

        for r in roms input do
            record r (Path.Combine(outDir, Path.GetFileNameWithoutExtension r + ".csv")) frames

        0
    | [ "diff"; a; b ] -> diff a b
    | _ ->
        eprintfn "usage: record <rom-file-or-dir> <out-dir> [frames] | diff <before-dir> <after-dir>"
        2
