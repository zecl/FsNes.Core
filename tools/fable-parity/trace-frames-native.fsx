// ネイティブ Core のフレームハッシュトレースを吐く（TraceFrames.fs と diff する golden）。
// フレームごとに FrameBuffer(PPU) と DrainAudio(APU) の FNV-1a 32bit ハッシュを出力する。
// 使い方: dotnet fsi trace-frames-native.fsx <rom> <frames> <out>
// 事前に: dotnet build src/FsNes.Core -c Debug
#r "../../src/FsNes.Core/bin/Debug/net11.0/FsNes.Core.dll"

open FsNes.Core
open FsNes.Core.Emulator

let argv =
    System.Environment.GetCommandLineArgs()
    |> Array.skipWhile (fun a -> not (a.EndsWith ".fsx"))

let romPath = argv.[1]
let frames = int argv.[2]
let outPath = argv.[3]

// FNV-1a 32bit 変種: 要素単位で h = (h ^^^ v) * 16777619（uint32 wrap）。
// JS 側（TraceFrames.fs）と同一定義であることが唯一の要件（>>> 0 / Math.imul で再現）。
let inline fnvMix (h: uint32) (v: uint32) = (h ^^^ v) * 16777619u

let hashFrame (fb: uint32[]) =
    let mutable h = 2166136261u

    for v in fb do
        h <- fnvMix h v

    h

let hashAudio (samples: int16[]) =
    let mutable h = 2166136261u

    for s in samples do
        h <- fnvMix h (uint32 (uint16 s))

    h

let bytes = System.IO.File.ReadAllBytes romPath

match NesEmulator.LoadRomBytes bytes with
| Error e -> printfn "load error: %A" e
| Ok emu ->
    let e = emu :> IEmulator
    let sb = System.Text.StringBuilder()

    for i in 1..frames do
        e.RunFrame()
        let fb = hashFrame e.FrameBuffer
        let au = hashAudio (e.DrainAudio())

        sb.Append(sprintf "frame %04d fb=%08X au=%08X" i fb au).Append('\n') |> ignore

    System.IO.File.WriteAllText(outPath, sb.ToString())
    printfn "wrote %d frames -> %s" frames outPath
