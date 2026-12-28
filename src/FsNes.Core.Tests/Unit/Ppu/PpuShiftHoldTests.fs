module FsNes.Core.Tests.Unit.Ppu.PpuShiftHoldTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private both = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable

/// 列ごとにタイルと属性が違う画面。タイル n の上の行は n のビット列（下の面だけ）
let private mkBus (line: int) (cycle: int) =
    let ppu =
        { PpuState.create () with
            Mask = both ||| 0x06uy
            Scanline = line
            Cycle = cycle }

    let chr = Array.init 0x2000 (fun i -> if i &&& 8 = 0 then byte (i >>> 4) else 0uy)

    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = chr
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus = PpuBus(chr, Horizontal)

    for i in 0..0x3BF do
        bus.Write(0x2000us + uint16 i, byte (0x40 + (i &&& 31) * 5))

    for i in 0x3C0..0x3FF do
        bus.Write(0x2000us + uint16 i, byte (i * 0x1B))

    Bus.create cart Nrom ppu bus

let private skip (n: int) (b: BusState) =
    let mutable b = b

    for _ in 1..n do
        b <- Bus.write b 0x0000us 0uy

    b

let private mask (value: byte) (b: BusState) = Bus.write b 0x2001us value

let private column (b: BusState) (from: int) (count: int) =
    [ for i in from .. from + count - 1 -> b.Ppu.BgSrcColorBit.[i], b.Ppu.BgSrcPal.[i] ]

let private held (b: BusState) =
    [ for h in b.Ppu.BgHeld -> h &&& 3uy, h >>> 2 ]

/// 切らずに描いた行の、ドット順の中身
let private whole (line: int) =
    let b = mkBus line 0
    PpuBackground.catchUpFetch b.Ppu b.PpuBus 33 |> ignore
    column b 0 264

[<Theory>]
[<InlineData(97)>]
[<InlineData(98)>]
[<InlineData(99)>]
[<InlineData(100)>]
[<InlineData(101)>]
[<InlineData(102)>]
[<InlineData(103)>]
[<InlineData(104)>]
let ``途中で切ると、止まった位置から読み込み済みの分が残り、その先は色番号 2 になる`` (cycle: int) =
    let b = mkBus 0 cycle |> mask 0x06uy
    let first = b.Ppu.Cycle + 2
    let loaded = (first / 8 + 2) * 8
    let source = whole 0

    for i in 0..15 do
        if first + i < loaded then
            (held b).[i] |> should equal source.[first + i]
        else
            (held b).[i] |> should equal (2uy, snd source.[loaded - 1])

[<Theory>]
[<InlineData(97)>]
[<InlineData(98)>]
[<InlineData(99)>]
[<InlineData(100)>]
[<InlineData(101)>]
[<InlineData(102)>]
[<InlineData(103)>]
[<InlineData(104)>]
let ``戻した位置から残った 16 ドットが出て、次のタイルは切った所の続きになる`` (cycle: int) =
    let b = mkBus 0 cycle |> mask 0x06uy
    let stopped = b.Ppu.Cycle + 2
    let kept = held b
    let b = b |> skip 8 |> mask (both ||| 0x06uy)
    let first = b.Ppu.Cycle + 2
    column b first 16 |> should equal kept

    PpuBackground.catchUpFetch b.Ppu b.PpuBus 33 |> ignore
    let source = whole 0
    let next = (first / 8 + 2) * 8
    let expected = (stopped / 8 + 2) * 8
    column b next 8 |> should equal source.[expected .. expected + 7]

[<Theory>]
[<InlineData(0x10uy)>]
[<InlineData(0x08uy)>]
let ``片方だけ残せば止まらない`` (layer: byte) =
    let b = mkBus 0 100
    b.Ppu.BgHeld.[0] <- 0xFFuy
    let b = b |> mask (layer ||| 0x06uy) |> skip 4 |> mask (both ||| 0x06uy)
    b.Ppu.BgHeld.[0] |> should equal 0xFFuy
    PpuBackground.catchUpFetch b.Ppu b.PpuBus 33 |> ignore
    column b 0 264 |> should equal (whole 0)

[<Fact>]
let ``行の絵を描き終えて切ると、次に戻した行に 34 枚目の絵が残る`` () =
    let b = mkBus 0 250 |> skip 4
    b.Ppu.Cycle |> should be (greaterThan 256)
    b.Ppu.Cycle |> should be (lessThan 319)
    let b = mask 0x06uy b
    let kept = held b
    // 33 枚目は隣の名前表の 1 列目。水平ミラーなので同じ名前表の 1 列目、34 枚目はその次の列
    let source = whole 0
    kept.[0..7] |> should equal source.[0..7]
    kept.[8..15] |> should equal source.[8..15]

    let mutable b = b

    while b.Ppu.Scanline = 0 || b.Ppu.Cycle < 60 do
        b <- skip 1 b

    let b = mask (both ||| 0x06uy) b
    b.Ppu.Scanline |> should equal 1
    column b (b.Ppu.Cycle + 2) 16 |> should equal kept

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``切るときの読み直しは、A12 の知らせを止めたかどうかを変えない`` (suppressed: bool) =
    let b = mkBus 0 280
    b.PpuBus.SuppressA12 <- suppressed
    PpuBackground.holdShift b.Ppu b.PpuBus
    b.PpuBus.SuppressA12 |> should equal suppressed

[<Fact>]
let ``切った書き込みは、V を変えない`` () =
    let b = mkBus 0 280
    b.Ppu.V <- 0x2345us
    PpuBackground.holdShift b.Ppu b.PpuBus
    b.Ppu.V |> should equal 0x2345us

let private machine () =
    let rom = Array.zeroCreate<byte> (16 + 0x4000 + 0x2000)
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |] 0 rom 0 6

    match NesMachine.loadRomBytes rom with
    | Ok m -> m
    | Error e -> failwithf "%A" e

[<Fact>]
let ``止まった中身はセーブに残り、欄の無い古いセーブは空で読む`` () =
    let m = machine ()
    let ppu = NesMachine.ppu m
    Array.blit [| 1uy .. 16uy |] 0 ppu.BgHeld 0 16
    ppu.BgFetchV <- 0x1234us
    Array.blit [| 1uy .. 78uy |] 0 ppu.SprHeld 0 78
    let bytes = SaveState.serialize (SaveState.toDto m)

    let load (bytes: byte[]) =
        match SaveState.deserialize bytes |> Result.bind (SaveState.applyChecked (machine ())) with
        | Ok m -> NesMachine.ppu m
        | Error e -> failwith e

    let same = load bytes
    same.BgHeld |> should equal [| 1uy .. 16uy |]
    same.BgFetchV |> should equal 0x1234us
    same.SprHeld |> should equal [| 1uy .. 78uy |]

    let node =
        System.Text.Json.Nodes.JsonNode.Parse(System.Text.Encoding.UTF8.GetString bytes)
        |> nonNull
        |> _.AsObject()

    node.["SprHeld"] <- System.Text.Json.Nodes.JsonValue.Create(System.Convert.ToBase64String [| 1uy .. 74uy |])
    let shorter = load (System.Text.Encoding.UTF8.GetBytes(node.ToJsonString()))

    shorter.SprHeld
    |> should equal (Array.append [| 1uy .. 74uy |] (Array.zeroCreate 4))

    node.Remove "BgHeld" |> should equal true
    node.Remove "BgFetchV" |> should equal true
    node.Remove "SprHeld" |> should equal true
    let old = load (System.Text.Encoding.UTF8.GetBytes(node.ToJsonString()))
    old.BgHeld |> should equal (Array.zeroCreate<byte> 16)
    old.SprHeld |> should equal (Array.zeroCreate<byte> 78)
