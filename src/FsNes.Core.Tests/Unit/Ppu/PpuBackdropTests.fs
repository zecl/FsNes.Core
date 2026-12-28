module FsNes.Core.Tests.Unit.Ppu.PpuBackdropTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 描画を止めているあいだ、V が $3F00〜$3FFF を指すと、背景色の代わりにその番地の色が出る。
// 出典: https://www.nesdev.org/wiki/PPU_palettes （Backdrop override）

let private newBus (mask: byte) (v: uint16) : BusState =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus([||], Horizontal)

    for i in 0..31 do
        if i &&& 0x13 <> 0x10 then
            ppuBus.Write(0x3F00us + uint16 i, byte (0x20 + i))

    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    ppu.Scanline <- 10
    ppu.Mask <- mask
    ppu.V <- v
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

let private writeAt (bus: BusState) (address: uint16) (value: byte) : int =
    Bus.write bus address value |> ignore
    bus.Ppu.Cycle

let private color (index: int) : uint32 = Palette.nesColors.[index]

let private runs (bus: BusState) (line: int) : (int * uint32) list =
    [ for x in 0..255 do
          let c = bus.Ppu.FrameBuffer.[line * 256 + x]

          if x = 0 || bus.Ppu.FrameBuffer.[line * 256 + x - 1] <> c then
              yield x, c ]

[<Theory>]
[<InlineData(0x3F00us, 0x20)>]
[<InlineData(0x3F05us, 0x25)>]
[<InlineData(0x3F04us, 0x24)>]
[<InlineData(0x3F10us, 0x20)>]
[<InlineData(0x3F14us, 0x24)>]
[<InlineData(0x3F25us, 0x25)>]
[<InlineData(0x3FFFus, 0x3F)>]
[<InlineData(0x7F05us, 0x25)>]
[<InlineData(0x3EFFus, 0x20)>]
[<InlineData(0x0005us, 0x20)>]
[<InlineData(0x4005us, 0x20)>]
let ``描画を止めた行は、V がパレットを指すとその色になる`` (v: uint16, expected: int) =
    let bus = newBus 0x00uy v
    finishLine bus
    runs bus 10 |> should equal [ 0, color expected ]

[<Theory>]
[<InlineData(0x08uy)>]
[<InlineData(0x10uy)>]
[<InlineData(0x18uy)>]
let ``背景かスプライトを描く行では、V がパレットを指しても背景色のまま`` (mask: byte) =
    let bus = newBus mask 0x3F05us
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x20 ]

[<Fact>]
let ``行の途中の $2006 は、2 回目の書き込みの 2 ドット前から色を変える`` () =
    let bus = newBus 0x00uy 0x3F05us
    idleTo 100 bus
    writeAt bus 0x2006us 0x3Fuy |> ignore
    let dot = writeAt bus 0x2006us 0x09uy
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x25; dot - 2, color 0x29 ]

[<Fact>]
let ``行の途中の $2007 の書き込みは、次の番地の色に進む`` () =
    let bus = newBus 0x00uy 0x3F05us
    idleTo 100 bus
    let first = writeAt bus 0x2007us 0x11uy
    let second = writeAt bus 0x2007us 0x12uy
    finishLine bus

    runs bus 10
    |> should equal [ 0, color 0x25; first - 2, color 0x26; second - 2, color 0x27 ]

    bus.PpuBus.Read 0x3F05us |> should equal 0x11uy

[<Fact>]
let ``行の途中の $2007 の読み出しも、次の番地の色に進む`` () =
    let bus = newBus 0x00uy 0x3F05us
    idleTo 100 bus
    Bus.read bus 0x2007us |> ignore
    let dot = bus.Ppu.Cycle
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x25; dot - 2, color 0x26 ]

[<Fact>]
let ``行の途中で描画を止めると、そこから V の色になる`` () =
    let bus = newBus 0x08uy 0x3F05us
    idleTo 100 bus
    let dot = writeAt bus 0x2001us 0x00uy
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x20; dot + 1, color 0x25 ]

[<Fact>]
let ``途中の切り替えは、次の行に残らない`` () =
    let bus = newBus 0x00uy 0x3F05us
    idleTo 100 bus
    writeAt bus 0x2007us 0x11uy |> ignore
    finishLine bus
    finishLine bus
    runs bus 11 |> should equal [ 0, color 0x26 ]

[<Theory>]
[<InlineData(256)>]
[<InlineData(257)>]
[<InlineData(258)>]
[<InlineData(300)>]
let ``行を塗り終えたあとの $2007 は、その行を変えず、次の行の頭から効く`` (dot: int) =
    let bus = newBus 0x00uy 0x3F05us
    bus.Ppu.Cycle <- dot % 3
    idleTo (dot - 3) bus
    writeAt bus 0x2007us 0x11uy |> should equal dot
    finishLine bus
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x25 ]
    runs bus 11 |> should equal [ 0, color 0x26 ]

[<Fact>]
let ``V の色にも、白黒が掛かる`` () =
    let bus = newBus 0x01uy 0x3F15us
    idleTo 100 bus
    let dot = writeAt bus 0x2001us 0x00uy
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x30; dot - 2, color 0x35 ]

[<Fact>]
let ``画素を描かないコマでは、画を触らない`` () =
    let bus = newBus 0x00uy 0x3F05us
    bus.PpuBus.SkipPixels <- true
    idleTo 100 bus
    writeAt bus 0x2007us 0x11uy |> ignore
    finishLine bus
    bus.Ppu.FrameBuffer |> Array.forall (fun c -> c = 0u) |> should equal true
    bus.PpuBus.SkipPixels <- false
    finishLine bus
    runs bus 11 |> should equal [ 0, color 0x26 ]
