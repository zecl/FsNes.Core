module FsNes.Libretro.FSharp.Tests.SaveStateJsonTests

open System
open System.Text.Json
open System.Text.Json.Nodes
open Microsoft.FSharp.Reflection
open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator
open FsNes.Libretro.FSharp

type private State = SaveStateDto.SaveState

// 欄の一覧は型から取る。Core に欄が足されて書く側だけ抜けると、reflection 直列化とのバイト一致が崩れる。
let rec private fill (next: unit -> int) (t: Type) : objnull =
    if t = typeof<bool> then
        box (next () % 2 = 0)
    elif t = typeof<byte> then
        box (byte (next ()))
    elif t = typeof<uint16> then
        box (UInt16.MaxValue - uint16 (next ()))
    elif t = typeof<int> then
        let n = next ()
        box (if n % 3 = 0 then Int32.MinValue + n else n)
    elif t = typeof<uint32> then
        box (UInt32.MaxValue - uint32 (next ()))
    elif t = typeof<int64> then
        box (Int64.MinValue + int64 (next ()))
    elif t = typeof<uint64> then
        box (UInt64.MaxValue - uint64 (next ()))
    elif t = typeof<string> then
        box $"名前 \"<&+'>\" 🎮 {next ()}"
    elif t.IsArray then
        let item = nonNull (t.GetElementType())
        let items = Array.CreateInstance(item, 3)

        for i in 0..2 do
            items.SetValue(fill next item, i)

        box items
    elif FSharpType.IsRecord t then
        FSharpValue.MakeRecord(t, FSharpType.GetRecordFields t |> Array.map (fun p -> fill next p.PropertyType))
    else
        failwithf "埋め方を決めていない型: %s" t.Name

let private filled (seed: int) : State =
    let mutable n = seed

    let next () =
        n <- n + 1
        n

    nonNull (fill next typeof<State>) :?> State

let private blank: State =
    let empty (t: Type) : objnull =
        if t.IsValueType then Activator.CreateInstance t else null

    FSharpValue.MakeRecord(
        typeof<State>,
        FSharpType.GetRecordFields typeof<State>
        |> Array.map (fun p -> empty p.PropertyType)
    )
    :?> State

// F# のレコードの = は、欄が null だと落ちる。読んだ結果は Core の直列化に戻して比べる。
let private reread (state: State option) : byte[] =
    match state with
    | Some dto -> SaveState.serialize dto
    | None -> [||]

let private parse (bytes: byte[]) : JsonObject =
    (nonNull (JsonNode.Parse(ReadOnlySpan<byte> bytes))).AsObject()

let private toBytes (o: JsonObject) : byte[] =
    Text.Encoding.UTF8.GetBytes(o.ToJsonString())

let rec private reversed (o: JsonObject) : JsonObject =
    let r = JsonObject()

    for kv in Seq.rev (Seq.toArray o) do
        let value: JsonNode | null =
            match kv.Value with
            | null -> null
            | :? JsonObject as child -> reversed child
            | v -> v.DeepClone()

        r.Add(kv.Key, value)

    r

[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(100)>]
let ``全部の欄を埋めたセーブが reflection 直列化とバイト一致し、読み戻すと元に戻る`` (seed: int) =
    let dto = filled seed
    let bytes = SaveStateJson.serialize dto
    bytes |> should equal (SaveState.serialize dto)
    SaveStateJson.deserialize bytes = Some dto |> should equal true

[<Fact>]
let ``参照型の欄が全部 null のセーブも同じバイトになり、読み戻せる`` () =
    let bytes = SaveStateJson.serialize blank
    bytes |> should equal (SaveState.serialize blank)
    SaveStateJson.deserialize bytes |> reread |> should equal bytes

[<Fact>]
let ``欄の並びが逆でも、知らない欄が混ざっていても読める`` () =
    let dto = filled 0
    let root = parse (SaveStateJson.serialize dto)
    let backwards = reversed root
    SaveStateJson.deserialize (toBytes backwards) = Some dto |> should equal true

    root.Insert(3, "Unknown", JsonValue.Create 1)
    (nonNull root.["Cpu"]).AsObject().Insert(0, "Unknown", JsonArray())
    SaveStateJson.deserialize (toBytes root) = Some dto |> should equal true

let private sameAsReflection (label: string) (json: byte[]) =
    let outcome (read: unit -> State option) =
        try
            Ok(reread (read ()))
        with _ ->
            Error()

    let expected =
        outcome (fun () -> Some(nonNull (JsonSerializer.Deserialize<State> json)))

    if outcome (fun () -> SaveStateJson.deserialize json) <> expected then
        failwithf "%s の読み方が違う" label

    Result.isOk expected

let private pathsOf (root: JsonObject) : string list list =
    let paths =
        [ for kv in root do
              yield [ kv.Key ]

              match kv.Value with
              | :? JsonObject as child ->
                  for c in child do
                      yield [ kv.Key; c.Key ]
              | _ -> () ]

    paths.Length |> should be (greaterThan 200)
    paths

// JsonObject は同じ名前の欄を 2 つ持てないので、字で書き出しながら足す。
let rec private withExtra (o: JsonObject) (path: string list) (extra: string) (front: bool) : string =
    let name (key: string) = JsonSerializer.Serialize key

    let items =
        [ for kv in o do
              let value =
                  match path, kv.Value with
                  | key :: (_ :: _ as deeper), (:? JsonObject as child) when key = kv.Key ->
                      withExtra child deeper extra front
                  | _, null -> "null"
                  | _, v -> v.ToJsonString()

              yield name kv.Key + ":" + value ]

    let added =
        match path with
        | [ key ] -> [ name key + ":" + extra ]
        | _ -> []

    "{" + String.Join(",", (if front then added @ items else items @ added)) + "}"

let private oddValues =
    [ "null"
      "true"
      "0"
      "-1"
      "1.5"
      "99999999999999999999"
      "\"AQI=\""
      "\"?\""
      "[]"
      "[1]"
      "[null]"
      "{}" ]

[<Fact>]
let ``欄を 1 つ消したり違う型の値にしたりしたときの読み方が reflection と同じ`` () =
    let bytes = SaveStateJson.serialize (filled 0)
    let mutable accepted = 0
    let mutable rejected = 0

    let check (label: string) (json: byte[]) =
        if sameAsReflection label json then
            accepted <- accepted + 1
        else
            rejected <- rejected + 1

    for path in pathsOf (parse bytes) do
        let edit (change: JsonObject -> string -> unit) =
            let root = parse bytes

            let parent =
                match path with
                | [ a; _ ] -> (nonNull root.[a]).AsObject()
                | _ -> root

            change parent (List.last path)
            toBytes root

        let label = String.Join(".", path)
        check (label + " を消したとき") (edit (fun o key -> o.Remove key |> ignore))

        for value in oddValues do
            check (label + " = " + value + " のとき") (edit (fun o key -> o.[key] <- JsonNode.Parse value))

    accepted |> should be (greaterThan 500)
    rejected |> should be (greaterThan 500)

[<Fact>]
let ``同じ名前の欄が 2 つあるときの読み方が reflection と同じ`` () =
    let root = parse (SaveStateJson.serialize (filled 0))
    let other = parse (SaveStateJson.serialize (filled 1001))

    for path in pathsOf root do
        let otherValue =
            let node =
                path |> List.fold (fun (n: JsonNode) key -> nonNull n.[key]) (other :> JsonNode)

            node.ToJsonString()

        for front in [ true; false ] do
            let label =
                sprintf "%s が 2 つ（足したのは%s）" (String.Join(".", path)) (if front then "先頭" else "末尾")

            sameAsReflection label (Text.Encoding.UTF8.GetBytes(withExtra root path otherValue front))
            |> should equal true

            for value in oddValues do
                sameAsReflection (label + " " + value) (Text.Encoding.UTF8.GetBytes(withExtra root path value front))
                |> ignore

[<Fact>]
let ``JSON の null は None になる`` () =
    SaveStateJson.deserialize "null"B |> should equal (None: State option)
