module FsNes.Core.Tests.Unit.Ppu.PpuDataRenderingTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 描画中に $2007 を読み書きすると、V は 1 や 32 でなく、横に 1 タイル、縦に 1 行を同時に進む。
// 出典: https://www.nesdev.org/wiki/PPU_scrolling （$2007 reads and writes）

// 絵は縦の行ごとに変わる。タイル n の行 r は、色 1 が n、色 2 が r の bit で出る。
let private chr: byte[] =
    Array.init 0x2000 (fun a -> if a &&& 8 = 0 then byte (a >>> 4) else byte (a &&& 7))

let private newBus (mask: byte) (line: int) : BusState =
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

    for i in 0..31 do
        if i &&& 0x13 <> 0x10 then
            ppuBus.Write(0x3F00us + uint16 i, byte (0x20 + i))

    for a in 0x2000us .. 0x27FFus do
        ppuBus.Write(a, byte (a * 37us >>> 2))

    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    ppu.Scanline <- line
    ppu.Mask <- mask
    let bus = Bus.create cart Nrom ppu ppuBus
    bus.PpuDeferred <- false
    bus

let private idleTo (dot: int) (bus: BusState) : unit =
    while bus.Ppu.Cycle < dot do
        Bus.read bus 0x0000us |> ignore

let private finishLine (bus: BusState) : unit =
    let line = bus.Ppu.Scanline

    while bus.Ppu.Scanline = line do
        Bus.read bus 0x0000us |> ignore

let private line (bus: BusState) (y: int) : uint32[] =
    Array.sub bus.Ppu.FrameBuffer (y * 256) 256

// V がそのまま横と縦の位置になる行。
let private drawnFrom (v: uint16) : uint32[] =
    let bus = newBus 0x1Euy 10
    bus.Ppu.V <- v
    bus.Ppu.T <- v
    finishLine bus
    line bus 10

let private touch (write: bool) (bus: BusState) : unit =
    if write then
        Bus.write bus 0x2007us 0uy |> ignore
    else
        Bus.read bus 0x2007us |> ignore

[<Theory>]
[<InlineData(0x1Euy, 0x0000us, 0x1001us)>]
[<InlineData(0x0Auy, 0x0000us, 0x1001us)>]
[<InlineData(0x14uy, 0x0000us, 0x1001us)>]
[<InlineData(0x1Euy, 0x001Fus, 0x1400us)>]
[<InlineData(0x1Euy, 0x7000us, 0x0021us)>]
[<InlineData(0x1Euy, 0x73A0us, 0x0801us)>]
let ``描画中の読み書きは、V を横に 1 タイルと縦に 1 行進める`` (mask: byte, before: uint16, after: uint16) =
    for write in [ false; true ] do
        for ctrl in [ 0uy; 4uy ] do
            let bus = newBus mask 261
            bus.Ppu.Ctrl <- ctrl
            bus.Ppu.V <- before
            idleTo 100 bus
            touch write bus
            bus.Ppu.V |> should equal after

[<Theory>]
[<InlineData(0uy, 0x0001us)>]
[<InlineData(4uy, 0x0020us)>]
let ``描画を止めているときは、$2000 の幅だけ進む`` (ctrl: byte, after: uint16) =
    for mask, scanline in [ 0uy, 10; 0x1Euy, 245 ] do
        for write in [ false; true ] do
            let bus = newBus mask scanline
            bus.Ppu.Ctrl <- ctrl
            bus.Ppu.V <- 0us
            idleTo 100 bus
            touch write bus
            bus.Ppu.V |> should equal after

[<Fact>]
let ``描画中に続けて読んで無視された分は、進まない`` () =
    let bus = newBus 0x1Euy 261
    idleTo 100 bus
    touch false bus
    touch false bus
    bus.Ppu.V |> should equal 0x1001us

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``行の途中で読み書きすると、そのあとのタイルから 1 つ右と 1 行下になる`` (write: bool) =
    let bus = newBus 0x1Euy 10
    // 読んだ値がバッファに入るドットを偶数（108）にして、絵が化けない位置で読む。
    idleTo 99 bus
    touch write bus
    let dot = bus.Ppu.Cycle
    finishLine bus
    let before = drawnFrom 0x0000us
    let after = drawnFrom 0x1001us
    let edge = (dot + 24) / 8 * 8
    before |> should not' (equal after)
    line bus 10 |> should equal (Array.append before.[.. edge - 1] after.[edge..])
    finishLine bus
    line bus 11 |> should equal (drawnFrom 0x2000us)

// 描画中の番地のバスは背景とスプライトの読み込みが使っていて、V は出ない。
[<Theory>]
[<InlineData(0x1Euy, 10, false)>]
[<InlineData(0x1Euy, 245, true)>]
[<InlineData(0uy, 10, true)>]
let ``描画中の読み書きは、V の番地で MMC3 の割り込みを数えない`` (mask: byte, scanline: int, counted: bool) =
    for write in [ false; true ] do
        let bus = newBus mask scanline
        bus.PpuBus.OnAddress <- bus.Irq.NotifyAddress
        bus.Irq.SetLatch 5uy
        bus.Irq.ScheduleReload()
        bus.Irq.TickPpuMany 100
        bus.Ppu.V <- 0x1000us
        idleTo 100 bus
        touch write bus
        bus.Irq.FullSnapshot().ReloadPending |> should equal (not counted)
