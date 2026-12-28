module FsNes.Core.Tests.Unit.Ppu.PpuHybridAddressTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// ネームテーブルの読みは 2 ドットかかる。1 ドット目に番地の下 8 ビットを控え、2 ドット目に上 6 ビットと合わせて読む。
// $2006 の 2 回目がちょうど 2 ドット目に効くと、上は新しい V、下は控えた前の番地になる。
// 出典: AccuracyCoin の Hybrid Addresses

let private chr: byte[] =
    Array.init 0x4000 (fun a ->
        let row = a &&& 7
        let high = a &&& 8 <> 0

        match (a >>> 4) &&& 0xFF, a >= 0x1000 with
        | 1, false when not high -> 0xFFuy
        | 2, false when high || row = 1 -> 0xFFuy
        | 1, true when high -> 0xFFuy
        | _ -> 0uy)

let private OldV = 0x0040us

/// 左の面は透明なタイルだけ。右の面は色 1 のタイルで、前の番地の下 8 ビット（$59）だけ色 2（2 行目は色 3）。
let private newBus () : BusState =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 2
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

    for a in 0x2400us .. 0x27BFus do
        ppuBus.Write(a, 1uy)

    ppuBus.Write(0x2459us, 2uy)
    ppuBus.Write(0x27C0us, 0x55uy)

    for a in 0x27C1us .. 0x27FFus do
        ppuBus.Write(a, 0xAAuy)

    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    ppu.Scanline <- 10
    ppu.Mask <- 0x0Auy
    ppu.V <- OldV
    ppu.T <- OldV
    let bus = Bus.create cart Nrom ppu ppuBus
    bus.PpuDeferred <- false
    bus

let private idleTo (dot: int) (bus: BusState) : unit =
    while bus.Ppu.Cycle < dot do
        Bus.read bus 0x0000us |> ignore

/// $2006 の 2 回目を、ちょうど dot で書く。
let private writeAddress (bus: BusState) (high: byte) (dot: int) : unit =
    idleTo (dot - 6) bus
    Bus.write bus 0x2006us high |> ignore
    Bus.write bus 0x2006us 0uy |> ignore
    bus.Ppu.Cycle |> should equal dot

let private startFor (bus: BusState) (dot: int) : unit = bus.Ppu.Cycle <- dot % 3

let private finishLine (bus: BusState) : unit =
    let line = bus.Ppu.Scanline

    while bus.Ppu.Scanline = line do
        Bus.read bus 0x0000us |> ignore

let private color (index: int) : uint32 = Palette.nesColors.[index]

let private runs (bus: BusState) : (int * uint32) list =
    let at x = bus.Ppu.FrameBuffer.[10 * 256 + x]

    [ for x in 0..255 do
          if x = 0 || at (x - 1) <> at x then
              yield x, at x ]

[<Fact>]
let ``2 ドット目に効くと、そのタイルだけ前の番地の下 8 ビットで読む`` () =
    let bus = newBus ()
    startFor bus 182
    writeAddress bus 0x24uy 182
    finishLine bus

    runs bus
    |> should equal [ 0, color 0x20; 200, color 0x26; 208, color 0x25; 232, color 0x29 ]

[<Theory>]
[<InlineData(180, 200)>]
[<InlineData(181, 200)>]
[<InlineData(183, 200)>]
[<InlineData(184, 208)>]
[<InlineData(185, 208)>]
let ``ほかのドットで効くと、混ざった番地は出ない`` (dot: int) (first: int) =
    let bus = newBus ()
    startFor bus dot
    writeAddress bus 0x24uy dot
    finishLine bus

    runs bus
    |> should equal [ 0, color 0x20; first, color 0x25; first + 32, color 0x29 ]

[<Fact>]
let ``絵の行は、新しい V の行で読む`` () =
    let bus = newBus ()
    startFor bus 182
    writeAddress bus 0x14uy 182
    finishLine bus

    runs bus
    |> should equal [ 0, color 0x20; 200, color 0x27; 208, color 0x25; 232, color 0x29 ]

[<Fact>]
let ``MMC5 の拡張の絵も、混ざった番地の値で選ぶ`` () =
    let bus = newBus ()
    let extra = Array.zeroCreate<byte> 1024
    extra.[0x59] <- 0xC1uy
    bus.PpuBus.Write(0x2459us, 1uy)
    bus.PpuBus.SetExGraphics(true, extra)
    startFor bus 182
    writeAddress bus 0x24uy 182
    finishLine bus

    runs bus |> should equal [ 0, color 0x20; 200, color 0x2E; 208, color 0x21 ]

[<Fact>]
let ``右端の外のタイルでは、読み取りを進めない`` () =
    let bus = newBus ()
    startFor bus 246
    writeAddress bus 0x24uy 246
    bus.Ppu.BgFetchTile |> should equal 33
    bus.Ppu.BgFetchV |> should equal 0x2400us

[<Fact>]
let ``描画を切っているあいだは、読み取りを進めない`` () =
    let bus = newBus ()
    startFor bus 182
    idleTo 100 bus
    Bus.write bus 0x2001us 0uy |> ignore
    let tile = bus.Ppu.BgFetchTile
    writeAddress bus 0x24uy 182
    bus.Ppu.BgFetchTile |> should equal tile
    bus.Ppu.BgFetchV |> should equal 0x2400us
