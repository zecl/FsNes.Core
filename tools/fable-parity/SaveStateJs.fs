/// native が書いたセーブステートを JS で読み、すぐ JS で書き直してから 60 コマの画面のハッシュを出す。
/// 使い方: node tools/fable-parity/build/SaveStateJs.js <rom> <in.state.json> <out.state.json> <out.trace>
/// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build
module FsNes.Tools.SaveStateJs

open System.Text
open Fable.Core
open Fable.Core.JsInterop
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Tools.NodeJs

[<Emit("structuredClone($0)")>]
let private clone (o: obj) : obj = jsNative

[<Emit("delete $0[$1]")>]
let private remove (o: obj) (key: string) : unit = jsNative

[<Emit("$1 in $0")>]
let private has (o: obj) (key: string) : bool = jsNative

[<Emit("typeof $0")>]
let private kind (o: obj) : string = jsNative

[<Emit("Array.isArray($0)")>]
let private isArray (o: obj) : bool = jsNative

[<Emit("Object.keys($0)")>]
let private keysOf (o: obj) : string[] = jsNative

[<Emit("$0 === $1")>]
let private same (a: obj) (b: obj) : bool = jsNative

let private textOf (bytes: byte[]) : string = Encoding.UTF8.GetString bytes

let private bytesOf (o: obj) : byte[] =
    Encoding.UTF8.GetBytes(JS.JSON.stringify o)

// 無いか null でも読める欄
let private optional =
    [ "Settled"; "BgHeld"; "SprHeld"; "Mmc5ChrBg"; "Mmc5Audio"; "Sunsoft5BWave" ]

// 数と真偽のほかの欄すべての道筋
let rec private paths (o: obj) (parent: string list) : string list list =
    [ for k in keysOf o do
          let v: obj = o?(k)
          let path = parent @ [ k ]

          if not (List.contains k optional || isNull v || kind v = "number" || kind v = "boolean") then
              path

              if kind v = "object" && not (isArray v) then
                  yield! paths v path ]

let private edited (good: obj) (path: string list) (edit: obj -> string -> unit) : obj =
    let copy = clone good
    let parents = List.take (path.Length - 1) path
    let owner = (copy, parents) ||> List.fold (fun o k -> o?(k))
    edit owner (List.last path)
    copy

let private brokenSaves (good: obj) : (string * obj) list =
    [ for path in paths good [] do
          let name = String.concat "." path
          $"{name} = null", edited good path (fun o k -> o?(k) <- null)
          $"{name} を消す", edited good path remove

      for k, n in [ "Scanline", 300; "Scanline", -1; "Cycle", 400; "Cycle", -1 ] do
          $"Ppu.{k} = {n}", edited good [ "Ppu"; k ] (fun o k -> o?(k) <- n)

      for version in [ 23; 29 ] do
          $"FormatVersion = {version}", edited good [ "FormatVersion" ] (fun o k -> o?(k) <- version) ]

// 壊したセーブは断り、状態を変えない（.NET は SaveStateValidateTests が見る）
let private checkBroken (save: ISaveState) (good: obj) =
    let broken = brokenSaves good

    if broken.Length < 10 then
        failwith $"壊したセーブが少なすぎる: {broken.Length}"

    let before = textOf (save.SaveState())

    let refuse (label: string) (bytes: byte[]) =
        let threw =
            try
                save.LoadState bytes
                false
            with _ ->
                true

        if not threw then
            failwith $"壊したセーブを読めてしまった: {label}"

        if textOf (save.SaveState()) <> before then
            failwith $"断ったのに状態が変わった: {label}"

    for label, state in broken do
        refuse label (bytesOf state)

    refuse "4 MB を超える" (Array.create (4 * 1024 * 1024 + 1) 0x20uy)
    printfn $"savestate-js: 壊したセーブ {broken.Length + 1} 通りを断った"

// 項目が足される前のセーブも読める
let private checkOlder (save: ISaveState) (good: obj) =
    let without (keys: string list) : obj =
        let copy = clone good

        for k in keys do
            if not (has copy k) then
                failwith $"セーブに {k} が無い"

            remove copy k

        save.LoadState(bytesOf copy)
        JS.JSON.parse (textOf (save.SaveState()))

    let startsFrom (keys: string list) (key: string) (value: obj) =
        if not (same ((without keys)?(key)) value) then
            failwith $"{key} の無いセーブが {value} から始まらない"

    startsFrom [ "OpenBusAge" ] "OpenBusAge" 0
    startsFrom [ "DataBus" ] "DataBus" 0
    startsFrom [ "BgHeld"; "BgFetchV" ] "BgFetchV" 0
    without [ "SprHeld" ] |> ignore
    startsFrom [ "FrameIrqClear" ] "FrameIrqClear" false
    startsFrom [ "DmcStopPlan"; "DmcLateDma" ] "DmcStopPlan" 0

    if not (same ((without [ "Mmc5ChrBg" ])?Mmc5ChrBg?length) 0) then
        failwith "Mmc5ChrBg の無いセーブが空から始まらない"

    if not (same ((without [ "Mmc5Audio"; "Sunsoft5BWave" ])?Mmc5Audio?length) 0) then
        failwith "Mmc5Audio の無いセーブが空から始まらない"

    if not (same ((without [ "Sunsoft5BWave" ])?Sunsoft5BWave?length) 0) then
        failwith "Sunsoft5BWave の無いセーブが空から始まらない"

    without
        [ "Sunsoft5BWave"
          "Mmc5Audio"
          "Mmc5ChrBg"
          "DmcStopPlan"
          "DmcLateDma"
          "FrameIrqClear"
          "SprHeld"
          "BgHeld"
          "BgFetchV"
          "DataBus"
          "OpenBusAge"
          "Settled"
          "HasSettled"
          "NmiDepth" ]
    |> ignore

    for version in [ 24; 25; 26; 27; 28 ] do
        save.LoadState(bytesOf (edited good [ "FormatVersion" ] (fun o k -> o?(k) <- version)))

    printfn "savestate-js: 前の形のセーブ 10 通りを読めた"

let private hashPixels (pixels: uint32[]) : uint32 =
    let mutable h = fnvOffset

    for i in 0 .. pixels.Length - 1 do
        h <- fnvMix h pixels[i]

    h

let private hashRam (ram: byte[]) : uint32 =
    let mutable h = fnvOffset

    for i in 0 .. ram.Length - 1 do
        h <- fnvMix h ram[i]

    h

// savestate-native.fsx と同じボタン
let private button (frame: int) : byte =
    if frame >= 2 && frame < 5 then 0x08uy else 0uy

let private main (args: string[]) =
    match NesEmulator.LoadRomBytes(readBytes args[0]) with
    | Error e -> failwith $"ROM を読めない: {string e}"
    | Ok nes ->
        let emu = nes :> IEmulator
        let save = nes :> ISaveState
        let input = readBytes args[1]
        let good = JS.JSON.parse (textOf input)

        save.LoadState input
        writeBytes args[2] (save.SaveState())

        checkBroken save good
        checkOlder save good
        save.LoadState input

        let lines = ResizeArray<string>()

        for f in 0..59 do
            emu.SetInput(0, button f)
            emu.RunFrame()
            emu.DrainAudio() |> ignore
            let fb = (hex (hashPixels emu.FrameBuffer) 8).ToLower()
            let ram = (hex (hashRam (NesMachine.ram nes.Machine)) 8).ToLower()
            lines.Add $"{f} {fb} {ram}"

        writeLines args[3] lines

main (argv ())
