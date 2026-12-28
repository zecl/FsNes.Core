/// Fable で JS にした Core を Node で回し、src/FsNes.Core.Bench と同じ列で 1 フレームの時間を出す。
/// 使い方: node tools/fable-parity/build/BenchJs.js [--build <dir>] [--warmup 600] [--frames 3000] [--chunk 250] [--no-hash] [--label L] [rom ...]
/// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache
/// 測る Core は --build の先から実行時に読む。前の版の焼き先も同じ物差しで測れる
module FsNes.Tools.BenchJs

open Fable.Core
open FsNes.Core
open FsNes.Tools.NodeJs

[<Import("existsSync", "node:fs")>]
let private exists (path: string) : bool = jsNative

[<Import("basename", "node:path")>]
let private basename (path: string) (ext: string) : string = jsNative

[<Import("extname", "node:path")>]
let private extname (path: string) : string = jsNative

[<Import("resolve", "node:path")>]
let private resolve (path: string) : string = jsNative

[<Import("pathToFileURL", "node:url")>]
let private pathToFileURL (path: string) : obj = jsNative

[<Emit("import($0.href).then($1)")>]
let private importThen (url: obj) (next: obj -> unit) : unit = jsNative

[<Emit("$0.NesEmulator_LoadRomBytes_Z3F6BC7B1($1)")>]
let private loadRomBytes (core: obj) (rom: byte[]) : Result<IEmulator, obj> = jsNative

[<Emit("process.hrtime.bigint()")>]
let private now () : obj = jsNative

[<Emit("Number(process.hrtime.bigint() - $0)")>]
let private nsSince (start: obj) : float = jsNative

[<Emit("globalThis.gc?.()")>]
let private collect () : unit = jsNative

[<Emit("$0.toFixed(0)")>]
let private whole (value: float) : string = jsNative

[<Emit("console.error($0)")>]
let private complain (message: string) : unit = jsNative

type private Options =
    { Build: string
      Warmup: int
      Frames: int
      Chunk: int
      Hash: bool
      Label: string
      Roms: string list }

type private Timing =
    { Ns: float
      Best: float
      Median: float }

let rec private parse (opt: Options) (args: string list) : Options =
    match args with
    | [] -> { opt with Roms = List.rev opt.Roms }
    | "--no-hash" :: rest -> parse { opt with Hash = false } rest
    | "--build" :: v :: rest -> parse { opt with Build = v } rest
    | "--label" :: v :: rest -> parse { opt with Label = v } rest
    | "--warmup" :: v :: rest -> parse { opt with Warmup = int v } rest
    | "--frames" :: v :: rest -> parse { opt with Frames = int v } rest
    | "--chunk" :: v :: rest -> parse { opt with Chunk = int v } rest
    | rom :: rest -> parse { opt with Roms = rom :: opt.Roms } rest

let private defaults =
    { Build = "tools/fable-parity/build"
      Warmup = 600
      Frames = 3000
      Chunk = 250
      Hash = true
      Label = "run"
      Roms = [] }

let private defaultRoms =
    [ "samples/test-roms/nestest.nes"
      "samples/test-roms/instr_test_v5/all_instrs.nes"
      "samples/test-roms/mmc3_test/4-scanline_timing.nes"
      "samples/test-roms/apu_mixer/dmc.nes" ]

// src/FsNes.Core.Bench と同じ FNV-1a 64bit
let private offset = 14695981039346656037UL

let inline private fnv (h: uint64) (b: int) : uint64 =
    (h ^^^ uint64 (b &&& 0xff)) * 1099511628211UL

let private hashFrame (pixels: uint32[]) : uint64 =
    let mutable h = offset

    for px in pixels do
        h <- fnv (fnv (fnv h (int (px &&& 0xffu))) (int ((px >>> 8) &&& 0xffu))) (int ((px >>> 16) &&& 0xffu))

    h

let private hashAudio (first: uint64) (samples: int16[]) : uint64 =
    let mutable h = first

    for s in samples do
        h <- fnv (fnv h (int s)) (int s >>> 8)

    h

let private hex64 (h: uint64) : string = h.ToString("x16")

let private emulator (core: obj) (rom: string) : IEmulator =
    match loadRomBytes core (readBytes rom) with
    | Ok e -> e
    | Error e -> failwith $"{rom}: {string e}"

let private warmed (core: obj) (opt: Options) (rom: string) : IEmulator =
    let e = emulator core rom

    for _ in 1 .. opt.Warmup do
        e.RunFrame()
        e.DrainAudio() |> ignore

    e

let private verify (core: obj) (opt: Options) (rom: string) : string * string =
    let e = emulator core rom
    let mutable audio = offset

    for _ in 1 .. opt.Warmup + opt.Frames do
        e.RunFrame()
        audio <- hashAudio audio (e.DrainAudio())

    hex64 (hashFrame e.FrameBuffer), hex64 audio

let private measure (opt: Options) (frame: unit -> unit) : Timing =
    collect ()
    let chunks = ResizeArray<float>()
    let start = now ()

    for _ in 1 .. opt.Frames / opt.Chunk do
        let s = now ()

        for _ in 1 .. opt.Chunk do
            frame ()

        chunks.Add(nsSince s / float opt.Chunk)

    let ns = nsSince start / float opt.Frames
    let sorted = chunks.ToArray() |> Array.sort

    { Ns = ns
      Best = sorted[0]
      Median = sorted[sorted.Length / 2] }

let private bench (opt: Options) (roms: string list) (core: obj) =
    printfn
        "label\truntime\trom\tnsPerFrame\tbestChunkNs\tmedianChunkNs\tallocBytesPerFrame\tgen0\tframeHash\taudioHash"

    for rom in roms do
        let fh, ah = if opt.Hash then verify core opt rom else "-", "-"
        let e = warmed core opt rom
        let m = measure opt (fun () -> e.RunFrame())

        [ opt.Label
          "fable"
          basename rom (extname rom)
          whole m.Ns
          whole m.Best
          whole m.Median
          "-"
          "-"
          fh
          ah ]
        |> String.concat "\t"
        |> printfn "%s"

let private main (args: string[]) =
    let opt = parse defaults (List.ofArray args)

    if opt.Chunk < 1 || opt.Frames < opt.Chunk || opt.Frames % opt.Chunk <> 0 then
        complain $"--frames（{opt.Frames}）は --chunk（{opt.Chunk}）の 1 倍以上の倍数にする"
        exit 2

    let roms = if opt.Roms.IsEmpty then defaultRoms else opt.Roms
    let missing = roms |> List.filter (exists >> not)

    if not missing.IsEmpty then
        let names = String.concat ", " missing
        complain $"ROM が無い: {names}（dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full で揃う）"
        exit 2

    let core = resolve $"{opt.Build}/src/FsNes.Core/Emulator/NesEmulator.js"

    if not (exists core) then
        complain
            $"Fable の出力が無い: {resolve opt.Build}（dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache）"

        exit 2

    importThen (pathToFileURL core) (bench opt roms)

main (argv ())
