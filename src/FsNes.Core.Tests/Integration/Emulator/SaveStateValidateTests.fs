module FsNes.Core.Tests.Integration.Emulator.SaveStateValidateTests

open System
open System.IO
open System.Text
open System.Text.Json.Nodes
open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator

let private ines (mapper: int) (prgBanks: int) (chrBanks: int) (seed: int) =
    let rng = Random(seed)
    let nes2 = mapper > 255
    let h = Array.zeroCreate<byte> 16
    h.[0] <- 0x4Euy
    h.[1] <- 0x45uy
    h.[2] <- 0x53uy
    h.[3] <- 0x1Auy
    h.[4] <- byte prgBanks
    h.[5] <- byte chrBanks
    h.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    h.[7] <- byte ((mapper &&& 0xF0) ||| (if nes2 then 0x08 else 0))

    if nes2 then
        h.[8] <- byte ((mapper >>> 8) &&& 0x0F)

    let body = Array.zeroCreate<byte> (prgBanks * 16384 + chrBanks * 8192)
    rng.NextBytes body
    Array.append h body

let private step (m: NesMachine) (n: int) =
    let mutable i = 0
    let mutable go = true

    while go && i < n do
        match NesMachine.stepInPlace m with
        | ValueNone -> i <- i + 1
        | ValueSome _ -> go <- false

let private machine (mapper: int) =
    match NesMachine.loadRomBytes (ines mapper 4 2 mapper) with
    | Ok m ->
        step m 20_000
        m
    | Error e -> failwithf "mapper %d: %A" mapper e

let private json (m: NesMachine) =
    JsonNode.Parse(Encoding.UTF8.GetString(SaveState.serialize (SaveState.toDto m)))
    |> nonNull

let private bytesOf (n: JsonNode) =
    Encoding.UTF8.GetBytes(n.ToJsonString())

let private textOf (n: JsonNode | null) =
    match n with
    | null -> "null"
    | n -> n.ToJsonString()

let private shorten (s: string) =
    if s.Length <= 60 then s else s.Substring(0, 60) + "…"

let private tryBase64 (s: string) : byte[] option =
    let dst = Array.zeroCreate<byte> s.Length

    match Convert.TryFromBase64String(s, dst.AsSpan()) with
    | true, n when s <> "" -> Some(Array.truncate n dst)
    | _ -> None

let private describe (a: JsonNode | null) (b: JsonNode | null) : string =
    let stringOf (n: JsonNode | null) =
        match n with
        | :? JsonValue as v when v.GetValueKind() = Text.Json.JsonValueKind.String -> tryBase64 (v.GetValue<string>())
        | _ -> None

    match stringOf a, stringOf b with
    | Some x, Some y when x.Length = y.Length && x <> y ->
        let at =
            [ for i in 0 .. x.Length - 1 do
                  if x.[i] <> y.[i] then
                      i ]

        let i = List.head at
        sprintf "%d バイト中 %d バイト、はじめは [%d] の %d → %d" x.Length at.Length i x.[i] y.[i]
    | _ -> sprintf "%s → %s" (shorten (textOf a)) (shorten (textOf b))

let rec private differences (path: string) (a: JsonNode | null) (b: JsonNode | null) : string list =
    let under (k: string) = if path = "" then k else path + "." + k

    match a, b with
    | (:? JsonObject as x), (:? JsonObject as y) ->
        [ for k in Seq.distinct [ for kv in Seq.append x y -> kv.Key ] do
              if x.ContainsKey k && y.ContainsKey k then
                  yield! differences (under k) x.[k] y.[k]
              else
                  yield sprintf "%s: %s" (under k) (if x.ContainsKey k then "後に無い" else "前に無い") ]
    | (:? JsonArray as x), (:? JsonArray as y) when x.Count = y.Count ->
        [ for i in 0 .. x.Count - 1 do
              yield! differences (under (string i)) x.[i] y.[i] ]
    | _ when textOf a = textOf b -> []
    | _ -> [ sprintf "%s: %s" path (describe a b) ]

let private differenceOf (before: byte[]) (after: byte[]) : string option =
    if before = after then
        None
    else
        let names =
            try
                differences "" (JsonNode.Parse(ReadOnlySpan before)) (JsonNode.Parse(ReadOnlySpan after))
            with e ->
                [ "JSON として読めない: " + e.Message ]

        let same = Seq.zip before after |> Seq.takeWhile (fun (x, y) -> x = y) |> Seq.length

        let around (b: byte[]) =
            let from = max 0 (same - 40)
            Encoding.UTF8.GetString(b, from, min 80 (b.Length - from))

        [ sprintf "セーブが変わった: %d → %d バイト、%d バイト目から違う" before.Length after.Length same
          yield! names
          "前: " + around before
          "後: " + around after ]
        |> String.concat "\n"
        |> Some

let private shouldBeSameState (before: byte[]) (after: byte[]) : unit =
    differenceOf before after |> Option.iter (fun d -> failwith d)

let rec private paths (path: string list) (n: JsonNode) : string list list =
    match n with
    | :? JsonObject as o ->
        [ for kv in o do
              if
                  not (
                      List.contains kv.Key [ "Settled"; "BgHeld"; "SprHeld"; "Mmc5ChrBg"; "Mmc5Audio"; "Sunsoft5BWave" ]
                  )
              then
                  let p = path @ [ kv.Key ]

                  match kv.Value with
                  | null -> ()
                  | :? JsonObject as c ->
                      yield p
                      yield! paths p c
                  | :? JsonArray -> yield p
                  | v when v.GetValueKind() = Text.Json.JsonValueKind.String -> yield p
                  | _ -> () ]
    | _ -> []

let private setNull (root: JsonNode) (path: string list) =
    let r = root.DeepClone()
    let mutable cur = r

    for p in List.take (path.Length - 1) path do
        cur <- nonNull cur.[p]

    (cur :?> JsonObject).[List.last path] <- null
    r

let rec private setAll (keys: Set<string>) (value: int) (n: JsonNode) =
    match n with
    | :? JsonObject as o ->
        for k in [ for kv in o -> kv.Key ] do
            if keys.Contains k then
                o.[k] <- JsonValue.Create value
            else
                match o.[k] with
                | null -> ()
                | c -> setAll keys value c
    | _ -> ()

[<Fact>]
let ``正しいセーブはそのまま読める`` () =
    for mapper in [ 0; 1; 4; 5; 16; 24; 85 ] do
        match SaveState.deserialize (bytesOf (json (machine mapper))) with
        | Ok _ -> ()
        | Error e -> failwithf "mapper %d: %s" mapper e

[<Fact>]
let ``オブジェクト・配列・文字列の項目を 1 つでも null にしたセーブは断る`` () =
    for mapper in [ 0; 1; 4; 5; 16; 24; 85 ] do
        let root = json (machine mapper)
        let ps = paths [] root
        ps.Length |> should be (greaterThan 10)

        for p in ps do
            match SaveState.deserialize (bytesOf (setNull root p)) with
            | Error _ -> ()
            | Ok _ -> failwithf "mapper %d: %s を null にしても読めた" mapper (String.Join(".", p))

[<Fact>]
let ``Ppu の Scanline と Cycle が範囲外のセーブは断る`` () =
    let root = json (machine 0)

    for key, value in [ "Scanline", 300; "Scanline", -1; "Cycle", 400; "Cycle", -1 ] do
        let r = root.DeepClone()
        (nonNull r.["Ppu"]).[key] <- JsonValue.Create value

        match SaveState.deserialize (bytesOf r) with
        | Error _ -> ()
        | Ok _ -> failwithf "Ppu.%s = %d でも読めた" key value

[<Fact>]
let ``上限を超える大きさのセーブは中身を読まずに断る`` () =
    let bytes = Array.create (SaveState.MaxBytes + 1) (byte ' ')

    match SaveState.deserialize bytes with
    | Error e -> e |> should haveSubstring "大きすぎます"
    | Ok _ -> failwith "上限を超えても読めた"

[<Fact>]
let ``バンク番号が負や大きすぎるセーブを読んでも、回して例外を出さない`` () =
    let keys =
        set
            [ "UxromPrgBank"
              "Nina001Prg"
              "Mmc2PrgBank"
              "GxromPrgBank"
              "Bf9096Block"
              "VrcPrgLow"
              "BandaiPrg16"
              "Vrc7Prg2" ]

    for mapper in [ 16; 21; 22; 23; 25; 28; 34; 70; 72; 85; 86; 93; 228; 232 ] do
        for value in [ -1; Int32.MinValue; Int32.MaxValue ] do
            let m = machine mapper
            let r = json m
            setAll keys value r

            match SaveState.deserialize (bytesOf r) with
            | Error e -> failwithf "mapper %d value %d: %s" mapper value e
            | Ok dto ->
                match SaveState.applyDto m dto with
                | Error e -> failwithf "mapper %d value %d: %s" mapper value e
                | Ok m2 ->
                    try
                        step m2 5_000
                    with e ->
                        failwithf "mapper %d value %d: %s" mapper value (e.ToString())

[<Fact>]
let ``準備で失敗したセーブはライブの機械に触れずに断る`` () =
    let m = machine 4
    let before = SaveState.serialize (SaveState.toDto m)
    let dto = SaveState.toDto m

    let broken =
        { dto with
            Ram = Array.create dto.Ram.Length 0xAAuy
            Apu = Unchecked.defaultof<_> }

    match SaveState.applyDto m broken with
    | Error _ -> ()
    | Ok _ -> failwith "Apu が無くても適用できた"

    shouldBeSameState before (SaveState.serialize (SaveState.toDto m))

[<Fact>]
let ``TryLoadStateDto は範囲外を断り、状態を変えない`` () =
    let emu =
        match NesEmulator.LoadRomBytes(ines 4 4 2 4) with
        | Ok e -> e
        | Error e -> failwithf "%A" e

    let before = SaveState.serialize (emu.SaveStateDto())
    let dto = emu.SaveStateDto()

    match
        emu.TryLoadStateDto
            { dto with
                Ppu = { dto.Ppu with Scanline = 300 } }
    with
    | Error _ -> ()
    | Ok() -> failwith "Scanline 300 を読めた"

    shouldBeSameState before (SaveState.serialize (emu.SaveStateDto()))
    emu.TryLoadStateDto dto |> should equal (Ok(): Result<unit, string>)

[<Fact>]
let ``スロットのファイルが上限を超えるなら読む前に断る`` () =
    let dir = Path.Combine(Path.GetTempPath(), "fsnes-slot-" + string (Guid.NewGuid()))
    Directory.CreateDirectory dir |> ignore

    try
        let m = machine 0
        let path = Path.Combine(dir, SaveState.slotFileName "big" 1)

        do
            use fs = File.Create path
            fs.SetLength(int64 SaveState.MaxBytes + 1L)

        match SaveState.loadFromSlot dir "big" 1 m with
        | Error e -> e |> should haveSubstring "大きすぎます"
        | Ok _ -> failwith "上限を超えても読めた"
    finally
        Directory.Delete(dir, true)

let rec private refPaths (path: string list) (t: Type) : string list list =
    if Microsoft.FSharp.Reflection.FSharpType.IsRecord t then
        [ for f in Microsoft.FSharp.Reflection.FSharpType.GetRecordFields t do
              let ft = f.PropertyType

              if
                  not ft.IsValueType
                  && not (
                      List.contains f.Name [ "Settled"; "BgHeld"; "SprHeld"; "Mmc5ChrBg"; "Mmc5Audio"; "Sunsoft5BWave" ]
                  )
              then
                  let p = path @ [ f.Name ]
                  yield p

                  if ft.IsArray then
                      let et = nonNull (ft.GetElementType())

                      if not et.IsValueType then
                          yield p @ [ "0" ]
                          yield! refPaths (p @ [ "0" ]) et
                  else
                      yield! refPaths p ft ]
    else
        []

let private dtoWithNull (root: JsonNode) (p: string list) =
    let r = root.DeepClone()
    let mutable cur = r

    for k in List.take (p.Length - 1) p do
        cur <-
            match cur with
            | :? JsonArray as a -> nonNull a.[int k]
            | _ -> nonNull cur.[k]

    match cur with
    | :? JsonArray as a -> a.[int (List.last p)] <- null
    | _ -> (cur :?> JsonObject).[List.last p] <- null

    System.Text.Json.JsonSerializer.Deserialize<SaveStateDto.SaveState>(r.ToJsonString())
    |> nonNull

[<Fact>]
let ``missing は DTO のどの参照の欄を null にしても名前を返す`` () =
    let root = json (machine 4)
    let ps = refPaths [] typeof<SaveStateDto.SaveState>
    ps.Length |> should be (greaterThan 80)

    for p in ps do
        let dto = dtoWithNull root p

        match SaveState.missing dto with
        | Some _ -> ()
        | None -> failwithf "%s を null にしても missing が見逃した" (String.Join(".", p))

// 読ませるセーブは、ライブと全部の部品で違う値にする。同じ値だと、途中まで書いてから落ちても見えない
let private otherDto (mapper: int) =
    let d = SaveState.toDto (machine mapper)
    let flip (a: byte[]) = Array.map (fun b -> b ^^^ 0x15uy) a

    { d with
        Ram = flip d.Ram
        PrgRam = flip d.PrgRam
        Vram = flip d.Vram
        Palette = flip d.Palette
        ChrRam = flip d.ChrRam
        SuppressA12 = not d.SuppressA12
        DataBus = d.DataBus ^^^ 0x15uy
        Mmc3Irq =
            { d.Mmc3Irq with
                Latch = d.Mmc3Irq.Latch ^^^ 0x15uy }
        Cpu = { d.Cpu with A = d.Cpu.A ^^^ 0x15uy }
        Mapper =
            { d.Mapper with
                ChrLatch =
                    { d.Mapper.ChrLatch with
                        Bank0FD = d.Mapper.ChrLatch.Bank0FD ^^^ 1
                        Bank0FE = d.Mapper.ChrLatch.Bank0FE ^^^ 1 }
                Mmc5ExRam = flip d.Mapper.Mmc5ExRam
                Mmc5MultA = d.Mapper.Mmc5MultA ^^^ 0x15uy
                GxromPrgBank = d.Mapper.GxromPrgBank ^^^ 1 } }

let private atomicMappers =
    [ 0; 4; 5; 9; 10; 16; 18; 19; 24; 65; 67; 69; 73; 85; 96; 118 ]

let private alwaysRefused =
    [ "Ram"
      "PrgRam"
      "Vram"
      "Palette"
      "ChrRam"
      "Mmc3Irq"
      "Controllers"
      "Controllers.0"
      "Cpu"
      "Ppu"
      "Apu"
      "Mapper"
      "Sync" ]

[<Fact>]
let ``applyDto はどの参照の欄が null でも、断るならライブの機械を 1 バイトも変えない`` () =
    let ps = refPaths [] typeof<SaveStateDto.SaveState>

    for mapper in atomicMappers do
        let root =
            JsonNode.Parse(Encoding.UTF8.GetString(SaveState.serialize (otherDto mapper)))
            |> nonNull

        let m = machine mapper
        let original = SaveState.toDto m
        let before = SaveState.serialize original

        for p in ps do
            let name = String.Join(".", p)

            match SaveState.applyDto m (dtoWithNull root p) with
            | Error _ ->
                differenceOf before (SaveState.serialize (SaveState.toDto m))
                |> Option.iter (failwithf "mapper %d: %s が null のセーブを断ったのに状態が変わった\n%s" mapper name)
            | Ok _ when List.contains name alwaysRefused -> failwithf "mapper %d: %s が null でも読めた" mapper name
            | Ok _ ->
                match SaveState.applyDto m original with
                | Ok _ -> shouldBeSameState before (SaveState.serialize (SaveState.toDto m))
                | Error e -> failwithf "mapper %d: 元のセーブに戻せない: %s" mapper e

[<Fact>]
let ``applyDto は部品を使い回すマッパーでも、読んだ値がそのまま残る`` () =
    for mapper in atomicMappers do
        let dto = otherDto mapper
        let m = machine mapper

        match SaveState.applyDto m dto with
        | Error e -> failwithf "mapper %d: %s" mapper e
        | Ok m2 ->
            let again = SaveState.toDto m2
            again.Ram |> should equal dto.Ram
            again.Mmc3Irq |> should equal dto.Mmc3Irq

            let fresh = SaveState.mapperFromDto dto.Mapper
            again.Mapper |> should equal (SaveState.mapperToDto fresh)

            again.ChrBanks
            |> should equal (FsNes.Core.Mapper.Mapper.chrBankOffsets fresh (NesMachine.cartridge m2))

[<Fact>]
let ``LoadStateDto は欠けたセーブで例外を出し、状態を変えない`` () =
    let emu =
        match NesEmulator.LoadRomBytes(ines 4 4 2 4) with
        | Ok e -> e
        | Error e -> failwithf "%A" e

    let before = SaveState.serialize (emu.SaveStateDto())
    let dto = emu.SaveStateDto()

    let broken =
        { dto with
            Ram = Array.create dto.Ram.Length 0xAAuy
            Apu = Unchecked.defaultof<_> }

    (fun () -> emu.LoadStateDto broken) |> should throw typeof<Exception>
    shouldBeSameState before (SaveState.serialize (emu.SaveStateDto()))

let rec private leaves (path: string list) (n: JsonNode | null) : string list list =
    match n with
    | :? JsonObject as o ->
        [ for kv in o do
              yield! leaves (path @ [ kv.Key ]) kv.Value ]
    | :? JsonArray as a when a.Count > 0 ->
        [ for i in 0 .. a.Count - 1 do
              yield! leaves (path @ [ string i ]) a.[i] ]
    | _ -> [ path ]

let private child (n: JsonNode) (k: string) : JsonNode | null =
    match n with
    | :? JsonArray as a -> a.[int k]
    | _ -> n.[k]

let private changed (n: JsonNode | null) : JsonNode | null =
    match n with
    | :? JsonValue as v ->
        match v.GetValueKind() with
        | Text.Json.JsonValueKind.True -> JsonValue.Create false
        | Text.Json.JsonValueKind.False -> JsonValue.Create true
        | Text.Json.JsonValueKind.Number -> JsonValue.Create -12345
        | _ ->
            match tryBase64 (v.GetValue<string>()) with
            | Some b ->
                b.[b.Length - 1] <- b.[b.Length - 1] ^^^ 1uy
                JsonValue.Create(Convert.ToBase64String b)
            | None -> JsonValue.Create(v.GetValue<string>() + "x")
    | _ -> JsonValue.Create 1

[<Fact>]
let ``セーブが違えば、どの欄でも名前が失敗の表示に出る`` () =
    for mapper in [ 0; 4; 5; 24 ] do
        let root = json (machine mapper)
        let before = bytesOf root
        let ps = leaves [] root
        ps.Length |> should be (greaterThan 100)

        for p in ps do
            let r = root.DeepClone()

            let parent =
                List.take (p.Length - 1) p |> List.fold (fun n k -> nonNull (child n k)) r

            let last = List.last p
            let value = changed (child parent last)

            match parent with
            | :? JsonArray as a -> a.[int last] <- value
            | _ -> parent.[last] <- value

            let name = String.Join(".", p)

            let e = Assert.ThrowsAny<exn>(fun () -> shouldBeSameState before (bytesOf r))

            let named =
                e.Message.Split('\n') |> Array.filter (fun l -> l.StartsWith(name + ": "))

            if named.Length <> 1 || e.Message.Split('\n').Length <> 4 then
                failwithf "mapper %d: %s を変えたのに、表示が違う\n%s" mapper name e.Message

[<Fact>]
let ``欄の名前が出せない違いも、見逃さずに落とす`` () =
    let before = bytesOf (json (machine 0))

    for after in
        [ Array.append before [| 0x20uy |]
          Array.truncate (before.Length / 2) before
          [||] ] do
        let e = Assert.ThrowsAny<exn>(fun () -> shouldBeSameState before after)
        e.Message |> should haveSubstring "セーブが変わった"

    shouldBeSameState before (Array.copy before)
