module FsNes.Core.Tests.Integration.Mapper.Mmc5ChrBankTests

open System.IO
open System.Text
open System.Text.Json.Nodes
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper
open FsNes.Core.Tests.Support

// mmc5test_v2。ROM は $5120-$512B に「並びの何番目に書いたか」を書き、選ばれたバンクの番号が字で見える。
// 期待する字は、ROM の並びの表と nesdev wiki の決まりから計算する。

[<Literal>]
let private Rom = "mmc5test_v2/mmc5test.nes"

/// ROM の BankOrderData。値 n を書く先は $5120 + n
let private orders =
    [| [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11 ]
       [ 8; 9; 10; 11; 0; 1; 2; 3; 4; 5; 6; 7 ]
       [ 8; 0; 4; 9; 1; 5; 10; 2; 6; 3; 7; 11 ]
       [ 0; 4; 8; 1; 5; 9; 2; 6; 10; 11; 3; 7 ] |]

type private Screen =
    { Obj: string
      Bg: string
      Data: string }

let private text (banks: int list) =
    banks |> List.map (sprintf "%X") |> String.concat ""

/// $5120-$5127 と $5128-$512B に入る値
let private registers (order: int) =
    let at n = List.findIndex ((=) n) orders.[order]
    List.map at [ 0..7 ], List.map at [ 8..11 ]

let private lastIsBg (order: int) = List.last orders.[order] >= 8

let private tallScreen (order: int) (dataFromBg: bool) =
    let a, b = registers order

    { Obj = text a
      Bg = text b
      Data = text (if dataFromBg then b @ b else a) }

/// 8x8。objHigh・bgHigh はパターンテーブルの 1 を使うか
let private shortScreen (order: int) (objHigh: bool) (bgHigh: bool) =
    let a, _ = registers order

    let half high =
        if high then List.skip 4 a else List.take 4 a

    { Obj = text (half objHigh)
      Bg = text (half bgHigh)
      Data = text a }

let private chr =
    lazy
        (let rom = File.ReadAllBytes(TestRomPaths.romPath "mmc5test_v2" "mmc5test.nes")
         rom.[16 + int rom.[4] * 0x4000 ..])

/// タイル tile の画素の組。色 0 と 3 は同じ灰色なので 1 つにする
let private shape (bank: int) (tile: int) =
    let at = bank * 0x400 + tile * 16

    [| for y in 0..7 do
           for x in 7..-1..0 do
               let lo = int (chr.Value.[at + y] >>> x) &&& 1
               let hi = int (chr.Value.[at + y + 8] >>> x) &&& 1
               (lo ||| (hi <<< 1)) % 3 |]

let private shapes =
    lazy
        ([| for tile in [ 0x25; 0x27 ] -> tile, [| for bank in 0..15 -> shape bank tile |] |]
         |> Map.ofArray)

/// 画面の (x, y) に見える字のバンク番号。形が合うものが 1 つでなければ '?'
let private digit (emu: NesEmulator) (tile: int) (x: int) (y: int) =
    let frame = (emu :> IEmulator).FrameBuffer

    let seen =
        [| for dy in 0..7 do
               for dx in 0..7 -> frame.[(y + dy) * 256 + x + dx] |]

    let fits (want: int[]) =
        let pairs = Array.zip want seen |> Array.distinct

        pairs.Length = 3
        && (pairs |> Array.distinctBy snd).Length = 3
        && (pairs |> Array.distinctBy fst).Length = 3

    match
        [ for bank in 0..15 do
              if fits shapes.Value.[tile].[bank] then
                  bank ]
    with
    | [ bank ] -> sprintf "%X" bank
    | _ -> "?"

let private digits emu tile y (xs: int list) =
    xs |> List.map (fun x -> digit emu tile x y) |> String.concat ""

let private read (tall: bool) (emu: NesEmulator) =
    let bus = NesMachine.ppuBus emu.Machine

    { Obj =
        if tall then
            digits emu 0x27 120 [ 120..8..176 ]
        else
            digits emu 0x25 120 [ 152..8..176 ]
      Bg = digits emu 0x25 128 [ 152..8..176 ]
      Data = text [ for col in 15..22 -> int (bus.Read(0x2000us + uint16 (18 * 32 + col))) ] }

let private run (frames: int) (emu: NesEmulator) =
    for _ in 1..frames do
        (emu :> IEmulator).RunFrame()

let private press (button: NesButton) (emu: NesEmulator) =
    (emu :> IEmulator).SetInput(0, 1uy <<< NesButton.bit button)
    run 3 emu
    (emu :> IEmulator).SetInput(0, 0uy)
    run 5 emu

let private start () =
    match NesEmulator.LoadRom(TestRomPaths.romPath "mmc5test_v2" "mmc5test.nes") with
    | Ok emu ->
        run 30 emu
        emu
    | Error e -> failwith $"読み込めない {e}"

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: 8x16 は背景だけ $5128-$512B、$2007 は最後に書いた組`` () =
    let emu = start ()

    [ for order in 0..3 do
          let seen = read true emu
          press Right emu
          order, seen ]
    |> should equal [ for order in 0..3 -> order, tallScreen order (lastIsBg order) ]

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: 8x8 は全部 $5120-$5127`` () =
    let emu = start ()
    press Start emu

    [ for order in 0..3 do
          let seen = read false emu
          press Right emu
          order, seen ]
    |> should equal [ for order in 0..3 -> order, shortScreen order false true ]

    // 並び 1 は実機の報告がある: https://forums.nesdev.org/viewtopic.php?p=194120
    press Right emu

    read false emu
    |> should
        equal
        { Obj = "4567"
          Bg = "89AB"
          Data = "456789AB" }

    press A emu
    read false emu |> should equal (shortScreen 1 true true)
    press B emu
    read false emu |> should equal (shortScreen 1 true false)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: 8x8 にすると、書き直すまで $2007 は $5120-$5127 を読む`` () =
    let emu = start ()
    press Start emu
    press Start emu
    read true emu |> should equal (tallScreen 0 false)

    for _ in 1..4 do
        press Right emu

    read true emu |> should equal (tallScreen 0 true)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: 拡張属性の背景は ExRAM のバンクを使う`` () =
    let emu = start ()
    press Select emu
    read true emu |> should equal { tallScreen 0 true with Bg = "CDEF" }
    press Start emu

    read false emu
    |> should
        equal
        { shortScreen 0 false true with
            Bg = "CDEF" }

/// スプライトの行を除いた画面の全部の字
let private filled (emu: NesEmulator) =
    [ for row in 0..29 do
          if row <> 14 && row <> 15 then
              for col in 0..31 -> digit emu 0x25 (col * 8) (row * 8) ]
    |> List.distinct

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: 塗りつぶしの字も背景のバンクから出る`` () =
    let emu = start ()
    press Up emu
    let _, b = registers 0
    filled emu |> should equal [ text [ b.[0] ] ]
    press Start emu
    let a, _ = registers 0
    filled emu |> should equal [ text [ a.[4] ] ]
    press Select emu
    filled emu |> should equal [ "C" ]

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``mmc5test_v2: セーブを別の機械で読んでも同じ字が出る`` () =
    let emu = start ()
    let saved = (emu :> ISaveState).SaveState()

    let loaded = start ()
    press Right loaded
    (loaded :> ISaveState).LoadState saved
    run 2 loaded
    read true loaded |> should equal (tallScreen 0 true)

    // 背景用の欄が無いセーブは、ROM が書き直すと直る
    let old = (nonNull (JsonNode.Parse(Encoding.UTF8.GetString saved))).AsObject()
    old.Remove "Mmc5ChrBg" |> should equal true
    (nonNull old.["FormatVersion"]).GetValue<int>() |> should equal 26
    old.["FormatVersion"] <- JsonValue.Create 24
    let older = start ()
    (older :> ISaveState).LoadState(Encoding.UTF8.GetBytes(old.ToJsonString()))
    run 2 older
    read true older |> should equal { tallScreen 0 false with Bg = "0000" }
    press Right older
    read true older |> should equal (tallScreen 1 false)

let private blank () =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 2uy; 0x50uy |] 0 header 0 7

    match NesEmulator.LoadRomBytes(Array.append header (Array.zeroCreate 0xC000)) with
    | Ok emu -> emu
    | Error e -> failwith $"読み込めない {e}"

let private write (emu: NesEmulator) (address: int) (value: int) =
    NesMachine.write emu.Machine (uint16 address) (byte value)

let private bgOf (emu: NesEmulator) =
    match NesMachine.mapper emu.Machine with
    | Mmc5(s, _, _) -> List.ofArray s.ChrBgBanks, s.ChrBgLast
    | other -> failwith $"MMC5 でない {other}"

[<Fact>]
let ``背景用のバンクか最後に書いた組が 0 でないときだけ、セーブの版が 26 になる`` () =
    let versionAfter (writes: (int * int) list) =
        let emu = blank ()

        for address, value in writes do
            write emu address value

        (SaveState.toDto emu.Machine).FormatVersion

    versionAfter [] |> should equal 24

    versionAfter [ for address in 0x5120..0x5127 -> address, 0xFF ]
    |> should equal 24

    for address in 0x5128..0x512B do
        (address, versionAfter [ address, 0 ]) |> should equal (address, 24)
        (address, versionAfter [ address, 1 ]) |> should equal (address, 26)

    versionAfter [ 0x2000, 0x20; 0x5128, 0 ] |> should equal 26
    versionAfter [ 0x2000, 0x20; 0x5128, 0; 0x5120, 0 ] |> should equal 24

[<Fact>]
let ``版 26 のセーブは背景用のバンクを戻し、欄の無い版 24 は 0 から始まる`` () =
    let emu = blank ()
    write emu 0x2000 0x20

    for i in 0..3 do
        write emu (0x5128 + i) (9 + i)

    let saved = SaveState.serialize (SaveState.toDto emu.Machine)

    let load (bytes: byte[]) =
        let other = blank ()
        write other 0x5128 0x77

        match SaveState.deserialize bytes |> Result.bind (SaveState.applyDto other.Machine) with
        | Ok machine ->
            match NesMachine.mapper machine with
            | Mmc5(s, _, _) -> List.ofArray s.ChrBgBanks, s.ChrBgLast
            | mapper -> failwith $"MMC5 でない {mapper}"
        | Error e -> failwith e

    bgOf emu |> should equal ([ 9; 10; 11; 12 ], true)
    load saved |> should equal ([ 9; 10; 11; 12 ], true)

    let old = (nonNull (JsonNode.Parse(Encoding.UTF8.GetString saved))).AsObject()
    old.["FormatVersion"] <- JsonValue.Create 24
    old.Remove "Mmc5ChrBg" |> should equal true

    load (Encoding.UTF8.GetBytes(old.ToJsonString()))
    |> should equal ([ 0; 0; 0; 0 ], false)
