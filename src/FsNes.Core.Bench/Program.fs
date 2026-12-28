module FsNes.Core.Bench.Program

open System
open System.Diagnostics
open System.IO
open FsNes.Core
open FsNes.Core.Emulator

let private offset = 14695981039346656037UL

let inline private fnv (acc: uint64) (b: byte) = (acc ^^^ uint64 b) * 1099511628211UL

let private hashFrame (fb: uint32[]) =
    let mutable h = offset

    for px in fb do
        h <- fnv h (byte px)
        h <- fnv h (byte (px >>> 8))
        h <- fnv h (byte (px >>> 16))

    h

let private hashAudio (h0: uint64) (s: int16[]) =
    let mutable h = h0

    for v in s do
        h <- fnv h (byte v)
        h <- fnv h (byte (v >>> 8))

    h

type private Options =
    { Label: string
      Warmup: int
      Preheat: int
      Frames: int
      Chunk: int
      Cpu: int
      Load: bool
      Count: int
      IdleSkip: bool
      Roms: string list }

let private defaultRoms =
    [ "samples/test-roms/nestest.nes"
      "samples/test-roms/instr_test_v5/all_instrs.nes"
      "samples/test-roms/mmc3_test/4-scanline_timing.nes"
      "samples/test-roms/apu_mixer/dmc.nes" ]

let rec private parse (o: Options) (args: string list) =
    match args with
    | "--label" :: v :: rest -> parse { o with Label = v } rest
    | "--warmup" :: v :: rest -> parse { o with Warmup = int v } rest
    | "--preheat" :: v :: rest -> parse { o with Preheat = int v } rest
    | "--frames" :: v :: rest -> parse { o with Frames = int v } rest
    | "--chunk" :: v :: rest -> parse { o with Chunk = int v } rest
    | "--cpu" :: v :: rest -> parse { o with Cpu = int v } rest
    | "--no-idle-skip" :: rest -> parse { o with IdleSkip = false } rest
    | "--load" :: rest -> parse { o with Load = true } rest
    | "--count" :: v :: rest -> parse { o with Count = int v } rest
    | rom :: rest -> parse { o with Roms = o.Roms @ [ rom ] } rest
    | [] -> o

let private runtime =
    if Runtime.CompilerServices.RuntimeFeature.IsDynamicCodeSupported then
        "jit"
    else
        "aot"

let private load (o: Options) (rom: string) =
#if HAS_IDLE_SKIP
    NesEmulator.LoadRom rom
    |> Result.map (fun emu ->
        emu.IdleSkip <- o.IdleSkip
        emu)
#else
    if not o.IdleSkip then
        failwith "この版の FsNes.Core には IdleSkip が無い"

    NesEmulator.LoadRom rom
#endif

let private verify (o: Options) (rom: string) =
    match load o rom with
    | Error e -> Error $"{rom}: {e}"
    | Ok emu ->
        let ie = emu :> IEmulator
        let mutable audio = offset

        for _ in 1 .. o.Warmup + o.Frames do
            ie.RunFrame()
            audio <- hashAudio audio (ie.DrainAudio())

        Ok(hashFrame ie.FrameBuffer, audio)

type private Measured =
    { Ns: float
      Best: float
      Median: float
      Alloc: float
      Gen0: int
      Jitted: int64 }

let private measure (o: Options) (frame: unit -> unit) =
    GC.Collect()
    GC.WaitForPendingFinalizers()
    GC.Collect()

    let chunks = Array.zeroCreate<float> (o.Frames / o.Chunk)
    let gc0 = GC.CollectionCount 0
    let jit0 = Runtime.JitInfo.GetCompiledMethodCount false
    let a0 = GC.GetAllocatedBytesForCurrentThread()
    let all = Stopwatch.StartNew()

    for k in 0 .. chunks.Length - 1 do
        let sw = Stopwatch.StartNew()

        for _ in 1 .. o.Chunk do
            frame ()

        chunks.[k] <- sw.Elapsed.TotalNanoseconds / float o.Chunk

    all.Stop()
    let a1 = GC.GetAllocatedBytesForCurrentThread()
    let gc1 = GC.CollectionCount 0
    let jit1 = Runtime.JitInfo.GetCompiledMethodCount false
    let frames = float (chunks.Length * o.Chunk)
    let sorted = Array.sort chunks

    { Ns = all.Elapsed.TotalNanoseconds / frames
      Best = sorted.[0]
      Median = sorted.[sorted.Length / 2]
      Alloc = float (a1 - a0) / frames
      Gen0 = gc1 - gc0
      Jitted = jit1 - jit0 }

// 数の字は地域の設定によらず小数点を . にする（読む側の instr.fsx・ab.fsx が数として読む）
let private inv = System.Globalization.CultureInfo.InvariantCulture

let private row (o: Options) (name: string) (m: Measured) (frameHash: string) (audioHash: string) =
    String.Join(
        "\t",
        [| o.Label
           runtime
           name
           m.Ns.ToString("F0", inv)
           m.Best.ToString("F0", inv)
           m.Median.ToString("F0", inv)
           m.Alloc.ToString("F1", inv)
           m.Gen0.ToString(inv)
           frameHash
           audioHash
           m.Jitted.ToString(inv) |]
    )

let private loadsPerRow = 100

let private warmedUp (o: Options) (rom: string) =
    match load o rom with
    | Error e -> Error $"{rom}: {e}"
    | Ok emu ->
        let ie = emu :> IEmulator

        for _ in 1 .. o.Warmup do
            ie.RunFrame()
            ie.DrainAudio() |> ignore

        Ok emu

let private preheat (o: Options) (rom: string) =
    (Ok(), [ 1 .. o.Preheat ])
    ||> List.fold (fun state _ ->
        state
        |> Result.bind (fun () -> warmedUp o rom)
        |> Result.map (fun emu ->
            let ie = emu :> IEmulator

            for _ in 1 .. o.Frames do
                ie.RunFrame()))

let private bench (o: Options) (rom: string) =
    let name = Path.GetFileNameWithoutExtension rom

    match preheat o rom, warmedUp o rom, verify o rom with
    | Error e, _, _
    | _, Error e, _
    | _, _, Error e -> Error e
    | Ok(), Ok emu, Ok(frameHash, audioHash) ->
        let ie = emu :> IEmulator
        let full = measure o ie.RunFrame
        let line = row o name full (frameHash.ToString("x16")) (audioHash.ToString("x16"))

        if not o.Load then
            Ok [ line ]
        else
            warmedUp o rom
            |> Result.map (fun emu ->
                let dto = emu.SaveStateDto()

                let load =
                    measure o (fun () ->
                        for _ in 1..loadsPerRow do
                            emu.LoadStateDto dto)

                [ line; row o (name + "/load*100") load "-" "-" ])

// 時計もハッシュの別の回も回さない。命令数を数える道具の下で、N フレームと 2N フレームの差を取るため
let private count (o: Options) (rom: string) =
    match load o rom with
    | Error e -> Error $"{rom}: {e}"
    | Ok emu ->
        let ie = emu :> IEmulator

        for _ in 1 .. o.Count do
            ie.RunFrame()
            ie.DrainAudio() |> ignore

        Ok(hashFrame ie.FrameBuffer)

[<EntryPoint>]
let main argv =
    let o =
        parse
            { Label = "run"
              Warmup = 600
              Preheat = 2
              Frames = 3000
              Chunk = 250
              Cpu = -1
              Load = false
              Count = 0
              IdleSkip = true
              Roms = [] }
            (List.ofArray argv)

    let roms = if o.Roms.IsEmpty then defaultRoms else o.Roms

    if o.Count > 0 then
        roms
        |> List.fold
            (fun code rom ->
                match count o rom with
                | Ok h ->
                    Console.Out.WriteLine $"{Path.GetFileNameWithoutExtension rom}\t{o.Count}\t{h:x16}"
                    code
                | Error e ->
                    Console.Error.WriteLine e
                    1)
            0
    elif o.Chunk < 1 || o.Frames < o.Chunk || o.Frames % o.Chunk <> 0 then
        Console.Error.WriteLine $"--frames（{o.Frames}）は --chunk（{o.Chunk}）の 1 倍以上の倍数にする"
        2
    else

        match roms |> List.filter (File.Exists >> not) with
        | [] ->
            let proc = Process.GetCurrentProcess()

            try
                proc.PriorityClass <- ProcessPriorityClass.High
            with _ ->
                ()

            if o.Cpu >= 0 && (OperatingSystem.IsWindows() || OperatingSystem.IsLinux()) then
                proc.ProcessorAffinity <- nativeint (1L <<< o.Cpu)

            Console.Out.WriteLine
                "label\truntime\trom\tnsPerFrame\tbestChunkNs\tmedianChunkNs\tallocBytesPerFrame\tgen0\tframeHash\taudioHash\tjitted"

            roms
            |> List.fold
                (fun code rom ->
                    match bench o rom with
                    | Ok lines ->
                        for l in lines do
                            Console.Out.WriteLine l

                        code
                    | Error e ->
                        Console.Error.WriteLine e
                        1)
                0
        | missing ->
            for m in missing do
                Console.Error.WriteLine
                    $"ROM が無い: {m}（dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full で揃う）"

            2
