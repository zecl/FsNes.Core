module FsNes.Core.Tests.Integration.Emulator.SaveStateRangeTests

open System
open System.Collections.Concurrent
open System.Threading
open Microsoft.FSharp.Reflection
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Apu
open FsNes.Core.Bus
open FsNes.Core.Emulator
open FsNes.Core.Emulator.SaveStateDto

// 壊れた整数の欄を持つセーブを読んでも、例外も無限ループも起きないこと。
// 正しいセーブは、読んでも 1 つの値も変わらないこと。

// 8 KB の bank を全部同じ中身にして、どの bank に切り替わってもプログラムが続くようにする。
// 全部の PRG の窓・$2007・$4015 を読み続け、$4000-$4013 に動く値を書く。
let private rom (mapper: int) : byte[] =
    let header = Array.zeroCreate<byte> 16

    [| 0x4Euy
       0x45uy
       0x53uy
       0x1Auy
       8uy
       4uy
       byte ((mapper &&& 0x0F) <<< 4)
       byte (mapper &&& 0xF0) |]
    |> Array.iteri (fun i b -> header.[i] <- b)

    let bank = Array.create 8192 0xEAuy

    [| 0xADuy; 0x00uy; 0x80uy; 0xADuy; 0x00uy; 0xA0uy; 0xADuy; 0x00uy |]
    |> Array.iteri (fun i b -> bank.[i] <- b)

    [| 0xC0uy; 0xADuy; 0x00uy; 0xE0uy; 0xADuy; 0x00uy; 0x60uy; 0xADuy |]
    |> Array.iteri (fun i b -> bank.[8 + i] <- b)

    [| 0x07uy; 0x20uy; 0xADuy; 0x15uy; 0x40uy; 0x4Cuy; 0x00uy; 0x80uy |]
    |> Array.iteri (fun i b -> bank.[16 + i] <- b)

    for i in 0x1FFA..2..0x1FFE do
        bank.[i] <- 0x00uy
        bank.[i + 1] <- 0x80uy

    Array.concat
        [ header
          Array.concat (Array.create 16 bank)
          Array.init 32768 (fun i -> byte (i * 7)) ]

let private load (mapper: int) : NesEmulator option =
    match NesEmulator.LoadRomBytes(rom mapper) with
    | Ok emu -> Some emu
    | Error _ -> None

let private mappers = [ 0..255 ] |> List.filter (fun mapper -> (load mapper).IsSome)

let private sounding (apu: ApuDto) : ApuDto =
    let pulse (p: PulseDto) =
        { p with
            Enabled = true
            LengthCounter = 100
            LengthHalt = true
            ConstantVolume = true
            Volume = 10
            TimerPeriod = 200 }

    { apu with
        Pulse1 = pulse apu.Pulse1
        Pulse2 = pulse apu.Pulse2
        Triangle =
            { apu.Triangle with
                Enabled = true
                LengthCounter = 100
                LengthHalt = true
                LinearCounter = 50
                LinearReloadValue = 50
                TimerPeriod = 200 }
        Noise =
            { apu.Noise with
                Enabled = true
                LengthCounter = 100
                LengthHalt = true
                ConstantVolume = true
                Volume = 10 }
        Dmc =
            { apu.Dmc with
                Enabled = true
                Loop = true
                BytesRemaining = 100
                StartLength = 100 } }

let private baseSave (emu: NesEmulator) : SaveState =
    (emu :> IEmulator).RunFrame()
    let dto = emu.SaveStateDto()

    { dto with
        Ppu = { dto.Ppu with Mask = 0x1Euy }
        Apu = sounding dto.Apu }

let private badValues = [ -1; Int32.MinValue; Int32.MaxValue; 256 ]

// 整数の欄と、整数の配列の 1 番目を 1 つずつ value に替えた写し。
let rec private broken (value: int) (record: obj) : (string * obj) list =
    let t = record.GetType()
    let names = FSharpType.GetRecordFields t |> Array.map (fun p -> p.Name)
    let values = FSharpValue.GetRecordFields record

    [ for i in 0 .. values.Length - 1 do
          let replaced (v: objnull) : obj =
              FSharpValue.MakeRecord(t, Array.mapi (fun j old -> if i = j then v else old) values)

          match values.[i] with
          | null -> ()
          | :? int -> yield names.[i], replaced (box value)
          | :? (int[]) as a when a.Length > 0 ->
              let copy = Array.copy a
              copy.[0] <- value
              yield names.[i] + "[0]", replaced (box copy)
          | v when FSharpType.IsRecord(v.GetType()) ->
              for name, inner in broken value v do
                  yield names.[i] + "." + name, replaced inner
          | _ -> () ]

let private run (emu: NesEmulator) (save: SaveState) : string option =
    try
        match emu.TryLoadStateDto save with
        | Ok _ ->
            for _ in 1..2 do
                (emu :> IEmulator).RunFrame()

            None
        | Error _ -> None
    with e ->
        Some(e.GetType().Name)

// casesOf は (名前, セーブ) の列。固まったら、そのとき動かしていた名前を出す。
let private shouldAllRun (mappers: int list) (casesOf: NesEmulator -> seq<string * SaveState>) =
    let failures = ConcurrentQueue<string>()

    let check (mapper: int) =
        let mutable current = "準備"

        let body () =
            let emu = (load mapper).Value

            for name, save in casesOf emu do
                current <- name

                match run emu save with
                | Some e -> failures.Enqueue(sprintf "mapper %d %s: %s" mapper name e)
                | None -> ()

        let thread = Thread(body)
        thread.IsBackground <- true
        thread.Start()

        if not (thread.Join 120_000) then
            failures.Enqueue(sprintf "mapper %d %s: 終わらない" mapper current)

    mappers |> List.toArray |> Array.Parallel.iter check
    Seq.toList failures |> should be Empty

[<Fact>]
let ``APU の整数の欄が 1 つ壊れたセーブを読んでも、落ちずに動く`` () =
    shouldAllRun [ 0 ] (fun emu ->
        let save = baseSave emu

        seq {
            for value in badValues do
                for name, apu in broken value save.Apu do
                    yield sprintf "%s = %d" name value, { save with Apu = unbox<ApuDto> apu }
        })

[<Fact>]
let ``マッパーの整数の欄が 1 つ壊れたセーブを読んでも、落ちずに動く`` () =
    // そのマッパーが使わない欄は、読んだあとの値が変わらないので飛ばす。
    shouldAllRun mappers (fun emu ->
        let save = baseSave emu

        seq {
            for value in badValues do
                for name, changed in broken value save.Mapper do
                    let candidate =
                        { save with
                            Mapper = unbox<MapperDto> changed }

                    if
                        name <> "Kind"
                        && emu.TryLoadStateDto candidate = Ok()
                        && emu.SaveStateDto().Mapper <> save.Mapper
                    then
                        yield sprintf "%s = %d" name value, candidate
        })

[<Fact>]
let ``DMC の番地が PRG の外を指すセーブを読んでも、落ちずに動く`` () =
    shouldAllRun mappers (fun emu ->
        let save = baseSave emu

        seq {
            for address in [ -1; 0; 0x1234; 0x10000; Int32.MinValue ] do
                let dmc =
                    { save.Apu.Dmc with
                        SampleAddress = address
                        StartAddress = address }

                yield
                    sprintf "SampleAddress = %d" address,
                    { save with
                        Apu = { save.Apu with Dmc = dmc } }
        })

[<Fact>]
let ``どのマッパーも、レジスタへ何を書いた状態でも、セーブを読んで値が変わらない`` () =
    for mapper in mappers do
        let emu = (load mapper).Value
        let cart = NesMachine.cartridge emu.Machine
        let rng = Random(mapper)
        let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)

        let mutable bus =
            Bus.create cart (Mapper.create cart).Value (PpuState.create ()) ppuBus

        let shouldSurvive (step: int) =
            let dto = SaveState.mapperToDto bus.Mapper

            if SaveState.mapperToDto (SaveState.mapperFromDto dto) <> dto then
                failwithf "mapper %d: %d 回書いた状態が、セーブを読むと変わる" mapper step

        shouldSurvive 0

        for step in 1..2000 do
            let value = if step % 5 = 0 then 0xFFuy else byte (rng.Next 256)
            bus <- Bus.write bus (uint16 (rng.Next(0x4100, 0x10000))) value

            if step % 10 = 0 then
                shouldSurvive step

// APU のレジスタへ、書くたびに変わる値を書き続ける NROM。
let private apuWriter: byte[] =
    let bytes = rom 0

    [| 0xE6uy; 0x00uy; 0xA5uy; 0x00uy; 0x0Auy; 0x65uy; 0x01uy; 0x85uy |]
    |> Array.iteri (fun i b -> bytes.[16 + i] <- b)

    [| 0x01uy; 0x9Duy; 0x00uy; 0x40uy; 0xE8uy; 0xE0uy; 0x14uy; 0xD0uy |]
    |> Array.iteri (fun i b -> bytes.[24 + i] <- b)

    [| 0xEFuy; 0xA9uy; 0x1Fuy; 0x8Duy; 0x15uy; 0x40uy; 0xA2uy; 0x00uy |]
    |> Array.iteri (fun i b -> bytes.[32 + i] <- b)

    [| 0x4Cuy; 0x00uy; 0x80uy |] |> Array.iteri (fun i b -> bytes.[40 + i] <- b)
    bytes

[<Fact>]
let ``APU のレジスタへ何を書いた状態でも、セーブを読んで値が変わらない`` () =
    match NesMachine.loadRomBytes apuWriter with
    | Error e -> failwithf "%A" e
    | Ok machine ->
        let mutable periods = Set.empty

        for step in 1..60_000 do
            NesMachine.step machine |> Result.isOk |> should equal true

            if step % 97 = 0 then
                let before = (SaveState.toDto machine).Apu
                periods <- periods.Add before.Pulse1.TimerPeriod

                match SaveState.applyDto machine (SaveState.toDto machine) with
                | Ok restored -> (SaveState.toDto restored).Apu |> should equal before
                | Error e -> failwith e

        periods.Count |> should be (greaterThan 50)

[<Fact>]
let ``ノイズの乱数がまだ回っていなくても、セーブには回したあとの値が入る`` () =
    match NesMachine.loadRomBytes apuWriter with
    | Error e -> failwithf "%A" e
    | Ok machine ->
        for _ in 1..1000 do
            NesMachine.step machine |> Result.isOk |> should equal true

        let noise = (NesMachine.apu machine).Noise
        noise.Pending <- noise.Pending + 1234
        let copy = { noise with Shift = noise.Shift }
        NoiseChannel.settle copy
        copy.Shift |> should not' (equal noise.Shift)

        (SaveState.toDto machine).Apu.Noise.Shift |> should equal copy.Shift
