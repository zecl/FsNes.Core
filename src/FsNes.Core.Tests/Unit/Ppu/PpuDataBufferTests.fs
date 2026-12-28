module FsNes.Core.Tests.Unit.Ppu.PpuDataBufferTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 描画中に $2007 を読むと、V の番地の値ではなく、PPU がそのとき読んでいる絵の値がバッファに入る。
// 入るのは、CPU が読むサイクルの頭から 6 ドットあと。
// 出典: AccuracyCoin の $2007 Stress Test と ALE + Read の注釈

let private chr: byte[] = Array.init 0x2000 (fun a -> byte ((a * 7) ^^^ (a >>> 5)))

/// V と T は 3 行目の頭（絵の行は 3）。背景の絵は $1000 から、スプライトの絵は $0000 から
let private newBus (line: int) : BusState =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = chr
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus(chr, Vertical)

    for i in 0..0x3FF do
        ppuBus.Write(0x2000us + uint16 i, byte i)
        ppuBus.Write(0x2400us + uint16 i, byte i ^^^ 0x55uy)

    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    Array.blit [| 5uy; 0x12uy; 0uy; 0uy; 5uy; 0x13uy; 0x80uy; 0uy |] 0 ppu.Oam 0 8
    ppu.Scanline <- line
    ppu.Mask <- 0x1Euy
    ppu.Ctrl <- 0x10uy
    ppu.V <- 0x3040us
    ppu.T <- 0x3040us
    let bus = Bus.create cart Nrom ppu ppuBus
    bus.PpuDeferred <- false
    bus

/// dot でバッファに入るように $2007 を読み、入った値を返す
let private bufferAt (bus: BusState) (dot: int) : byte =
    let cycle = dot - 6
    bus.Ppu.Cycle <- cycle % 3

    while bus.Ppu.Cycle < cycle - 3 do
        Bus.read bus 0x0000us |> ignore

    if bus.Ppu.Cycle < cycle then
        Bus.read bus 0x2007us |> ignore

    bus.Ppu.Cycle |> should equal cycle
    bus.Ppu.ReadBuf

[<Theory>]
// 背景: 番号、属性、絵の下、絵の上
[<InlineData(10, 0x2043)>]
[<InlineData(12, 0x23C0)>]
[<InlineData(14, 0x1433)>]
[<InlineData(16, 0x143B)>]
[<InlineData(18, 0x2044)>]
[<InlineData(20, 0x23C1)>]
[<InlineData(234, 0x205F)>]
[<InlineData(242, 0x2440)>]
[<InlineData(258, 0x2442)>]
// スプライト: 番号を 2 回、絵の下、絵の上。属性は読まない。空きの体は属性も $FF なので、上下が逆になる
[<InlineData(260, 0x2040)>]
[<InlineData(262, 0x0125)>]
[<InlineData(264, 0x012D)>]
[<InlineData(266, 0x2040)>]
[<InlineData(268, 0x2040)>]
[<InlineData(270, 0x0132)>]
[<InlineData(272, 0x013A)>]
[<InlineData(278, 0x0FF4)>]
[<InlineData(280, 0x0FFC)>]
// 次の行の頭の 2 枚
[<InlineData(322, 0x2040)>]
[<InlineData(324, 0x23C0)>]
[<InlineData(326, 0x1404)>]
[<InlineData(328, 0x140C)>]
[<InlineData(330, 0x2041)>]
// 行の終わりは番号を 2 回
[<InlineData(338, 0x2042)>]
[<InlineData(340, 0x2042)>]
// 次の行の頭
[<InlineData(343, 0x2042)>]
[<InlineData(345, 0x23C0)>]
let ``描画中に読むと、そのとき PPU が読む番地の値が入る`` (dot: int, address: int) =
    let bus = newBus 10
    bufferAt bus dot |> should equal (bus.PpuBus.Peek(uint16 address))

// 1 体目は番号 $12 の 10 行目、2 体目は番号 $13（絵は $1000 から）を上下反転した 5 行目
[<Theory>]
[<InlineData(262, 0x0132)>]
[<InlineData(264, 0x013A)>]
[<InlineData(270, 0x1125)>]
[<InlineData(272, 0x112D)>]
let ``縦 16 ドットのスプライトは、下半分の行も読む`` (dot: int, address: int) =
    let bus = newBus 10
    bus.Ppu.Ctrl <- 0x30uy
    bus.Ppu.Oam.[0] <- 0uy
    bus.Ppu.Oam.[4] <- 0uy
    bufferAt bus dot |> should equal (bus.PpuBus.Peek(uint16 address))

[<Fact>]
let ``プリレンダー行では、どの体も選ばれていない`` () =
    let bus = newBus PpuState.PreRenderScanline
    bus.Ppu.Ctrl <- 0x20uy
    bus.Ppu.Oam.[0] <- 250uy
    bufferAt bus 262 |> should equal (bus.PpuBus.Peek 0x1FF1us)

[<Theory>]
[<InlineData(239, 345)>]
[<InlineData(245, 100)>]
let ``PPU が絵を読まない行では、V の番地の値が入る`` (line: int, dot: int) =
    let bus = newBus line
    bus.Ppu.V <- 0x0123us
    bus.Ppu.T <- 0x0123us
    bus.Ppu.Mask <- 0uy
    let cycle = dot - 6
    bus.Ppu.Cycle <- cycle - 3
    bus.Ppu.Mask <- 0x1Euy
    Bus.read bus 0x2007us |> ignore
    bus.Ppu.Cycle |> should equal cycle
    bus.Ppu.ReadBuf |> should equal (bus.PpuBus.Peek 0x0123us)

[<Fact>]
let ``描画を切っていれば、見える行でも V の番地の値が入る`` () =
    let bus = newBus 10
    bus.Ppu.Mask <- 0uy
    bus.Ppu.V <- 0x0123us
    bufferAt bus 14 |> should equal (bus.PpuBus.Peek 0x0123us)

[<Fact>]
let ``CPU に返るのは、前に入っていた値のまま`` () =
    let bus = newBus 10
    bus.Ppu.ReadBuf <- 0x5Auy
    bus.Ppu.Cycle <- 100
    Bus.readValue bus 0x2007us |> should equal 0x5Auy

[<Fact>]
let ``次のサイクルで続けて読んでも、バッファは 1 回目のまま`` () =
    let bus = newBus 10
    let first = bufferAt bus 14
    Bus.read bus 0x2007us |> ignore
    bus.Ppu.ReadBuf |> should equal first
    first |> should not' (equal (bus.PpuBus.Peek 0x2044us))

// 番地を出すドット（奇数）に当たると、番地の下 8 ビットは直前に読んだ値のままになる。
// 出典: AccuracyCoin の ALE + Read の注釈
[<Theory>]
[<InlineData(13, 0x1433, 0x23C0)>]
[<InlineData(15, 0x143B, 0x1433)>]
[<InlineData(17, 0x2044, 0x143B)>]
[<InlineData(19, 0x23C1, 0x2044)>]
[<InlineData(259, 0x2040, 0x2442)>]
[<InlineData(263, 0x012D, 0x0125)>]
[<InlineData(346, 0x1424, 0x23C0)>]
let ``番地を出すドットに当たると、直前に読んだ値が番地の下 8 ビットになる`` (dot: int, address: int, before: int) =
    let bus = newBus 10
    let actual = bufferAt bus dot

    let mixed =
        (uint16 address &&& 0x3F00us) ||| uint16 (bus.PpuBus.Peek(uint16 before))

    actual |> should equal (bus.PpuBus.Peek mixed)

/// 読み込んだ 1 タイル分の絵を、下と上の 2 バイトに戻す
let private patternOf (bus: BusState) (tile: int) : byte * byte =
    let bits = bus.Ppu.BgSrcColorBit

    let plane (p: int) =
        List.sum [ for i in 0..7 -> ((int bits.[tile * 8 + i] >>> p) &&& 1) <<< (7 - i) ]

    byte (plane 0), byte (plane 1)

// タイル 30 は番号 $5E で属性は $C7、タイル 29 は番号 $5D。絵の行は 3
[<Fact>]
let ``絵の下のバイトの番に当たると、そのタイルの下のバイトだけが化ける`` () =
    let bus = newBus 10
    let value = bufferAt bus 229
    value |> should equal (bus.PpuBus.Peek 0x15C7us)
    patternOf bus 30 |> should equal (value, bus.PpuBus.Peek 0x15EBus)
    bus.Ppu.BgSrcPal.[30 * 8] |> should equal 3uy
    bus.Ppu.BgFetchTile |> should equal 31
    bus.Ppu.BgFetchV |> should equal 0x4440us

[<Fact>]
let ``絵の上のバイトの番に当たると、そのタイルの上のバイトだけが化ける`` () =
    let bus = newBus 10
    let value = bufferAt bus 223
    let low = bus.PpuBus.Peek 0x15D3us
    value |> should equal (bus.PpuBus.Peek(0x1500us ||| uint16 low))
    patternOf bus 29 |> should equal (low, value)
    bus.Ppu.BgFetchTile |> should equal 30

[<Theory>]
[<InlineData(228)>]
[<InlineData(230)>]
let ``値を読むドットに当たれば、絵は化けない`` (dot: int) =
    let bus = newBus 10
    bufferAt bus dot |> ignore

    patternOf bus 29
    |> should equal (bus.PpuBus.Peek 0x15D3us, bus.PpuBus.Peek 0x15DBus)

    if bus.Ppu.BgFetchTile > 30 then
        patternOf bus 30
        |> should equal (bus.PpuBus.Peek 0x15E3us, bus.PpuBus.Peek 0x15EBus)

    let before = patternOf bus 29, patternOf bus 30
    PpuFetch.disturbPattern bus.Ppu bus.PpuBus 0xA5uy
    (patternOf bus 29, patternOf bus 30) |> should equal before

[<Theory>]
[<InlineData(225, 30)>]
[<InlineData(227, 30)>]
[<InlineData(253, 33)>]
let ``番号と属性の番や、右端の外では、読み込みを進めない`` (dot: int, tile: int) =
    let bus = newBus 10
    bufferAt bus dot |> ignore
    bus.Ppu.BgFetchTile |> should equal tile

[<Fact>]
let ``プリレンダー行では、背景の読み込みを始めない`` () =
    let bus = newBus PpuState.PreRenderScanline
    bufferAt bus 229 |> ignore
    bus.Ppu.BgFetchTile |> should equal -1
    patternOf bus 30 |> should equal (0uy, 0uy)

[<Fact>]
let ``MMC5 の拡張の絵では化けさせない`` () =
    let bus = newBus 10
    bus.PpuBus.SetExGraphics(true, Array.zeroCreate 1024)
    bufferAt bus 229 |> ignore
    bus.Ppu.BgFetchTile |> should equal 30
