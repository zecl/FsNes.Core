// セーブステートを native とブラウザ（Fable-JS）のあいだで持ち回れるか。SaveStateJs.fs と組で使う。
// 使い方:
//   dotnet fsi savestate-native.fsx save <rom> <frames> <out.state.json> <out.trace>  frames コマ回して書き、そのあと 60 コマの画面のハッシュを出す
//   dotnet fsi savestate-native.fsx load <rom> <in.state.json> <out.trace>            読んで 60 コマの画面のハッシュを出す
// 事前に: dotnet build src/FsNes.Core -c Debug
#r "../../src/FsNes.Core/bin/Debug/net11.0/FsNes.Core.dll"

open FsNes.Core
open FsNes.Core.Emulator

let argv =
    System.Environment.GetCommandLineArgs()
    |> Array.skipWhile (fun a -> not (a.EndsWith ".fsx"))

let emu =
    match NesEmulator.LoadRomBytes(System.IO.File.ReadAllBytes argv.[2]) with
    | Ok e -> e
    | Error e -> failwithf "%A" e

let ie = emu :> IEmulator

let run (n: int) =
    for _ in 1..n do
        ie.SetInput(0, 0uy)
        ie.RunFrame()
        ie.DrainAudio() |> ignore

// 読んだあとの 60 コマで押すボタン。止まった画面だと読み込みが崩れても同じハッシュになるので、Start でテストを走らせる
let button (f: int) = if f >= 2 && f < 5 then 0x08uy else 0uy

// trace-frames と同じ FNV-1a 32bit 変種
let hashFrame () =
    let mutable h = 2166136261u

    for v in ie.FrameBuffer do
        h <- (h ^^^ uint32 v) * 16777619u

    h

let hashRam () =
    let mutable h = 2166136261u

    for v in NesMachine.ram emu.Machine do
        h <- (h ^^^ uint32 v) * 16777619u

    h

let trace (outPath: string) =
    let lines =
        [ for f in 0..59 do
              ie.SetInput(0, button f)
              ie.RunFrame()
              ie.DrainAudio() |> ignore
              yield sprintf "%d %08x %08x" f (hashFrame ()) (hashRam ()) ]

    // WriteAllLines は Windows で CRLF を書き、JS 側の LF と diff がずれる
    System.IO.File.WriteAllText(outPath, String.concat "\n" lines + "\n")

match argv.[1] with
| "save" ->
    run (int argv.[3])
    System.IO.File.WriteAllBytes(argv.[4], (emu :> ISaveState).SaveState())
    trace argv.[5]
| "load" ->
    (emu :> ISaveState).LoadState(System.IO.File.ReadAllBytes argv.[3])
    trace argv.[4]
| m -> failwithf "save か load: %s" m
