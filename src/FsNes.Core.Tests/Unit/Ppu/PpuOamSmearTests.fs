module FsNes.Core.Tests.Unit.Ppu.PpuOamSmearTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 行の途中で描画を切ると、次に描画が有効になった行で、OAM の 1 行（8 バイト）が 0 行の写しになる。
// どの行かは、切ったときの置き場の番地で決まる。
// 出典: https://github.com/100thCoin/AccuracyCoin の `OAM Corruption` の注釈

[<Literal>]
let private On = 0x1Euy

[<Literal>]
let private Off = 0x06uy

/// OAM は行ごとに 0xC0 + 行の番号。どの体も画面の下の外
let private mkBus (line: int) (cycle: int) =
    let chr = Array.zeroCreate<byte> 0x2000

    let ppu =
        { PpuState.create () with
            Mask = On
            Scanline = line
            Cycle = cycle }

    for i in 0..255 do
        ppu.Oam.[i] <- byte (0xC0 + i / 8)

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

    Bus.create cart Nrom ppu (PpuBus(chr, Horizontal))

let private mask (value: byte) (b: BusState) = Bus.write b 0x2001us value

let private until (line: int) (cycle: int) (b: BusState) =
    let mutable b = b

    while b.Ppu.Scanline < line || (b.Ppu.Scanline = line && b.Ppu.Cycle < cycle) do
        b <- Bus.write b 0x0000us 0uy

    b

/// 0 行の写しになった行。1 バイトでも違えば数えない
let private smeared (b: BusState) =
    [ for row in 1..31 do
          if Array.sub b.Ppu.Oam (row * 8) 8 = Array.sub b.Ppu.Oam 0 8 then
              row ]

/// 書き込みに 3 ドット、効くまでに 4 ドットかかるので、番地を見るのは cycle + 7
let private cutAt (line: int) (seen: int) = mkBus line (seen - 7) |> mask Off

[<Theory>]
[<InlineData(9, 4)>]
[<InlineData(10, 5)>]
[<InlineData(62, 31)>]
[<InlineData(150, 0)>]
[<InlineData(258, 1)>]
[<InlineData(260, 3)>]
[<InlineData(264, 3)>]
[<InlineData(265, 4)>]
[<InlineData(300, 23)>]
[<InlineData(322, 0)>]
let ``切ったドットの番地の行が、戻した行で 0 行の写しになる`` (seen: int, row: int) =
    let b = cutAt 4 seen |> until 6 100
    smeared b |> should equal ([]: int list)
    smeared (mask On b) |> should equal (if row = 0 then [] else [ row ])

[<Fact>]
let ``選んでいる最中に切ると、番地は 4 の倍数に切り上がる`` () =
    let rows =
        [ for seen in 70..74 do
              let b = mkBus 4 (seen - 7)
              b.Ppu.Oam.[0] <- 3uy
              b |> mask Off |> until 6 100 |> mask On |> smeared ]

    rows |> should equal (List.replicate 5 [ 4 ])

[<Fact>]
let ``8 体そろったあとに切ると、0 行なので何も変わらない`` () =
    let b = mkBus 4 200

    for i in 0..7 do
        b.Ppu.Oam.[i * 4] <- 3uy

    let before = Array.copy b.Ppu.Oam
    let b = b |> mask Off |> until 6 100 |> mask On
    b.Ppu.Oam |> should equal before

[<Fact>]
let ``垂直帰線で戻すと、プリレンダー行までは変わらない`` () =
    let b = cutAt 4 10 |> until 245 0 |> mask On
    smeared (until 260 300 b) |> should equal ([]: int list)
    let b = until PpuState.PreRenderScanline 270 b
    smeared b |> should equal [ 5 ]
    b.Ppu.Oam.[5 * 8] <- 0xEEuy
    smeared (until PpuState.PreRenderScanline 330 b) |> should equal ([]: int list)

[<Fact>]
let ``垂直帰線で戻してすぐ切れば変わらず、次に戻したときに変わる`` () =
    let b = cutAt 4 10 |> until 245 0 |> mask On |> mask Off
    smeared (until PpuState.PreRenderScanline 330 b) |> should equal ([]: int list)
    let b = cutAt 4 10 |> until 245 0 |> mask On |> mask Off |> until 250 0 |> mask On
    smeared (until PpuState.PreRenderScanline 330 b) |> should equal [ 5 ]

[<Fact>]
let ``垂直帰線で戻したあと、プリレンダー行の初めで切ると、切ったときに変わる`` () =
    let b = cutAt 4 10 |> until 245 0 |> mask On |> until PpuState.PreRenderScanline 20
    smeared b |> should equal ([]: int list)
    smeared (mask Off b) |> should equal [ 5 ]

[<Fact>]
let ``垂直帰線で切っただけなら変わらない`` () =
    let b = mkBus 245 10 |> mask Off |> until 250 0 |> mask On
    smeared (until PpuState.PreRenderScanline 330 b) |> should equal ([]: int list)

[<Theory>]
[<InlineData(10, 5)>]
[<InlineData(260, 3)>]
let ``プリレンダー行で切っても種が残る`` (seen: int, row: int) =
    let b = cutAt PpuState.PreRenderScanline seen
    let b = b |> until PpuState.PreRenderScanline 330 |> mask On
    smeared b |> should equal [ row ]

[<Fact>]
let ``種は 1 回で使い切り、次のコマには残らない`` () =
    let b = cutAt 4 10 |> until 6 100 |> mask On
    smeared b |> should equal [ 5 ]
    b.Ppu.Oam.[5 * 8] <- 0xEEuy
    smeared (until PpuState.PreRenderScanline 330 b) |> should equal ([]: int list)

[<Fact>]
let ``写しで増えた体も、1 行の数に入る`` () =
    // 行 10 にいるのは 0〜3 行の 7 体。5 行が 0 行の写しになると 9 体
    let overflowed (seen: int) =
        let b = mkBus 3 100

        for i in 0..63 do
            b.Ppu.Oam.[i * 4] <- if i < 7 then 9uy else 0xFFuy

        b.Ppu.OamIndexFor <- Unchecked.defaultof<byte[]>

        let b = b |> until 4 (seen - 7) |> mask Off |> until 6 100 |> mask On |> until 12 0

        Bus.readValue b 0x2002us &&& 0x20uy <> 0uy

    overflowed 11 |> should equal true
    overflowed 322 |> should equal false
