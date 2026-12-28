/// Fable で JS にした Core のフレームハッシュトレースを吐く（trace-frames-native.fsx の golden と diff する）。
/// 使い方: node tools/fable-parity/build/TraceFrames.js <rom> <frames> <out>
/// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build
module FsNes.Tools.TraceFrames

open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Tools.NodeJs

let private hashFrame (pixels: uint32[]) : uint32 =
    let mutable h = fnvOffset

    for i in 0 .. pixels.Length - 1 do
        h <- fnvMix h pixels[i]

    h

let private hashAudio (samples: int16[]) : uint32 =
    let mutable h = fnvOffset

    for i in 0 .. samples.Length - 1 do
        h <- fnvMix h (low16 samples[i])

    h

let private main (args: string[]) =
    match NesEmulator.LoadRomBytes(readBytes args[0]) with
    | Error e ->
        printfn $"load error: {string e}"
        exit 1
    | Ok nes ->
        let emu = nes :> IEmulator
        let frames = int args[1]
        let lines = ResizeArray<string>()

        for i in 1..frames do
            emu.RunFrame()
            let fb = hashFrame emu.FrameBuffer
            let au = hashAudio (emu.DrainAudio())
            lines.Add $"frame {(string i).PadLeft(4, '0')} fb={hex fb 8} au={hex au 8}"

        writeLines args[2] lines
        printfn $"wrote {frames} frames -> {args[2]}"

main (argv ())
