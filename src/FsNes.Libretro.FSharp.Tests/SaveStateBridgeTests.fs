module FsNes.Libretro.FSharp.Tests.SaveStateBridgeTests

open System
open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator
open FsNes.Libretro.FSharp
open System.Text.Json.Nodes

let private nonTrivialEmu () : NesEmulator =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           1uy
           1uy
           1uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    let emu =
        match NesEmulator.LoadRomBytes(Array.append header (Array.zeroCreate (16 * 1024 + 8 * 1024))) with
        | Error e -> failwithf "%A" e
        | Ok emu -> emu

    let d = emu.SaveStateDto()

    emu.LoadStateDto
        { d with
            Cpu =
                { d.Cpu with
                    A = 0x11uy
                    X = 0x22uy
                    PC = 0xC5A0us }
            Ram = Array.init d.Ram.Length (fun i -> byte (i &&& 0xFF)) }

    emu

[<Fact>]
let ``fixedSizeFor は 1.5 倍を切り上げる`` () =
    SaveStateBridge.fixedSizeFor 100 |> should equal 150
    SaveStateBridge.fixedSizeFor 101 |> should equal 152
    SaveStateBridge.fixedSizeFor 0 |> should equal 0

[<Fact>]
let ``padToLength は末尾を空白で埋めて固定長にする`` () =
    SaveStateBridge.padToLength [| 0x7Buy; 0x7Duy |] 5
    |> should equal [| 0x7Buy; 0x7Duy; 0x20uy; 0x20uy; 0x20uy |]

[<Fact>]
let ``padToLength は超過長で例外`` () =
    (fun () -> SaveStateBridge.padToLength [| 1uy; 2uy; 3uy |] 2 |> ignore)
    |> should throw typeof<ArgumentException>

[<Fact>]
let ``実機の状態の JSON は Core の reflection 直列化とバイト一致する`` () =
    let emu = nonTrivialEmu ()
    let reflectionBytes = SaveState.serialize (SaveState.toDto emu.Machine)
    SaveStateJson.serialize (emu.SaveStateDto()) |> should equal reflectionBytes

[<Fact>]
let ``直列化 → パディング → 復元 → 再直列化が往復する`` () =
    let emu = nonTrivialEmu ()
    let original = SaveStateJson.serialize (emu.SaveStateDto())

    let padded =
        SaveStateBridge.padToLength original (SaveStateBridge.fixedSizeFor original.Length)

    match SaveStateJson.deserialize padded with
    | None -> failwith "deserialize が None を返した"
    | Some dto ->
        emu.LoadStateDto dto
        SaveStateJson.serialize (emu.SaveStateDto()) |> should equal original

[<Fact>]
let ``sramSize は SAVE_RAM（id 0）で battery の大きさを返し、それ以外は 0`` () =
    BatterySram.sramSize 0u 8192 |> should equal 8192
    BatterySram.sramSize 0u 256 |> should equal 256
    BatterySram.sramSize 1u 8192 |> should equal 0
    BatterySram.sramSize 0u 0 |> should equal 0

[<Fact>]
let ``shouldExposeData は SAVE_RAM で buffer があるときだけ true`` () =
    BatterySram.shouldExposeData 0u true |> should equal true
    BatterySram.shouldExposeData 1u true |> should equal false
    BatterySram.shouldExposeData 0u false |> should equal false

[<Fact>]
let ``shouldInject はまだ入れていなくて buffer があるときだけ true`` () =
    BatterySram.shouldInject false true |> should equal true
    BatterySram.shouldInject true true |> should equal false
    BatterySram.shouldInject false false |> should equal false

let private romFor (mapper: int) =
    let rng = Random(mapper)
    let h = Array.zeroCreate<byte> 16
    h.[0] <- 0x4Euy
    h.[1] <- 0x45uy
    h.[2] <- 0x53uy
    h.[3] <- 0x1Auy
    h.[4] <- 4uy
    h.[5] <- 2uy
    h.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    h.[7] <- byte (mapper &&& 0xF0)
    let body = Array.zeroCreate<byte> (4 * 16384 + 2 * 8192)
    rng.NextBytes body
    Array.append h body

let rec private nodePaths (path: string list) (n: JsonNode) : string list list =
    match n with
    | :? JsonObject as o ->
        [ for kv in o do
              let p = path @ [ kv.Key ]

              match kv.Value with
              | null -> ()
              | :? JsonObject as c ->
                  yield p
                  yield! nodePaths p c
              | :? JsonArray -> yield p
              | v when v.GetValueKind() = Text.Json.JsonValueKind.String -> yield p
              | _ -> () ]
    | _ -> []

let private edited (original: byte[]) (path: string list) (remove: bool) =
    let root = JsonNode.Parse(Text.Encoding.UTF8.GetString original) |> nonNull
    let mutable cur = root

    for p in List.take (path.Length - 1) path do
        cur <- nonNull cur.[p]

    let o = cur :?> JsonObject

    if remove then
        o.Remove(List.last path) |> ignore
    else
        o.[List.last path] <- null

    Text.Encoding.UTF8.GetBytes(root.ToJsonString())

let private tryLoad (emu: NesEmulator) (bytes: byte[]) =
    try
        SaveStateBridge.load emu bytes
    with _ ->
        false

let private rejects (emu: NesEmulator) (original: byte[]) (label: string) (bytes: byte[]) =
    if tryLoad emu bytes then
        failwithf "%s を読めてしまった" label

    if SaveStateJson.serialize (emu.SaveStateDto()) <> original then
        failwithf "%s で断ったのに状態が変わった" label

[<Fact>]
let ``load は正しいセーブを読み、範囲外や大きすぎるセーブは断って状態を変えない`` () =
    let emu = nonTrivialEmu ()
    let original = SaveStateJson.serialize (emu.SaveStateDto())
    SaveStateBridge.load emu original |> should equal true

    let ppu (key: string) (value: int) =
        let root = JsonNode.Parse(Text.Encoding.UTF8.GetString original) |> nonNull
        (nonNull root.["Ppu"]).[key] <- JsonValue.Create value
        Text.Encoding.UTF8.GetBytes(root.ToJsonString())

    rejects emu original "Ppu.Scanline = 300" (ppu "Scanline" 300)
    rejects emu original "Ppu.Scanline = -1" (ppu "Scanline" -1)
    rejects emu original "Ppu.Cycle = 400" (ppu "Cycle" 400)
    rejects emu original "4 MB 超え" (Array.create (SaveState.MaxBytes + 1) 0x20uy)

[<Fact>]
let ``load は項目を null にしたり消したりしたセーブを断り、状態を変えない`` () =
    for mapper in [ 0; 1; 4; 5; 16; 24; 85 ] do
        let emu =
            match NesEmulator.LoadRomBytes(romFor mapper) with
            | Ok e -> e
            | Error e -> failwithf "mapper %d: %A" mapper e

        let mutable i = 0

        while i < 20_000 do
            match NesMachine.stepInPlace emu.Machine with
            | ValueNone -> i <- i + 1
            | ValueSome _ -> i <- 20_000

        let original = SaveStateJson.serialize (emu.SaveStateDto())
        let root = JsonNode.Parse(Text.Encoding.UTF8.GetString original) |> nonNull

        let paths =
            nodePaths [] root
            |> List.filter (fun p ->
                not (
                    List.contains
                        (List.last p)
                        [ "Settled"; "BgHeld"; "SprHeld"; "Mmc5ChrBg"; "Mmc5Audio"; "Sunsoft5BWave" ]
                ))

        paths.Length |> should be (greaterThan 10)

        for p in paths do
            let label = sprintf "mapper %d %s" mapper (String.Join(".", p))
            rejects emu original (label + " = null") (edited original p false)
            rejects emu original (label + " を消す") (edited original p true)
