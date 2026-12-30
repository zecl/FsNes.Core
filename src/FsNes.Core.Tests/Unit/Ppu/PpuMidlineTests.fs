module FsNes.Core.Tests.Unit.Ppu.PpuMidlineTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 行の途中の $2000・$2001・$2006 は、書いた位置から右にだけ効く。
// 消した層は透明になるだけで、背景の読み込みは続く。$2001 は書いてから 3〜4 ドットあとに効く。
// 出典: https://www.nesdev.org/wiki/PPU_registers （Rendering control）

let private chr: byte[] =
    Array.init 0x2000 (fun a ->
        match a with
        | a when a < 8 -> 0xFFuy
        | a when a >= 0x20 && a < 0x28 -> 0xF0uy
        | a when a >= 0x1008 && a < 0x1010 -> 0xFFuy
        | _ -> 0uy)

let private newBus (mask: byte) : BusState =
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

    for a in 0x2400us .. 0x27BFus do
        ppuBus.Write(a, 1uy)

    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    ppu.Scanline <- 10
    ppu.Mask <- mask
    let bus = Bus.create cart Nrom ppu ppuBus
    bus.PpuDeferred <- false
    bus

let private putSprite0 (bus: BusState) (x: byte) : unit =
    Array.blit [| 5uy; 0uy; 0uy; x |] 0 bus.Ppu.Oam 0 4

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

let private hit (bus: BusState) : bool =
    bus.Ppu.Status &&& PpuState.SpriteZeroHit <> 0uy

[<Theory>]
[<InlineData(0x16uy)>]
[<InlineData(0x06uy)>]
let ``背景を途中で消して戻すと、そのあいだだけ背景色になる`` (off: byte) =
    let bus = newBus 0x1Euy
    idleTo 100 bus
    let first = writeAt bus 0x2001us off
    idleTo 160 bus
    let second = writeAt bus 0x2001us 0x1Euy
    finishLine bus

    runs bus 10
    |> should equal [ 0, color 0x21; first + 1, color 0x20; second + 1, color 0x21 ]

[<Fact>]
let ``左端 8 画素の背景を隠していると、途中で切り替えた行でも、ちょうど 8 画素だけ背景色になる`` () =
    let bus = newBus 0x1Cuy
    idleTo 100 bus
    writeAt bus 0x2001us 0x1Euy |> ignore
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x20; 8, color 0x21 ]

[<Fact>]
let ``途中の切り替えは、次の行に残らない`` () =
    let bus = newBus 0x1Euy
    idleTo 100 bus
    writeAt bus 0x2001us 0x16uy |> ignore
    idleTo 160 bus
    writeAt bus 0x2001us 0x1Euy |> ignore
    finishLine bus
    finishLine bus
    runs bus 11 |> should equal [ 0, color 0x21 ]

[<Fact>]
let ``スプライトを途中で消すと、そこから右のスプライトだけが消える`` () =
    let bus = newBus 0x1Euy
    putSprite0 bus 100uy
    bus.Ppu.Oam.[4] <- 5uy
    bus.Ppu.Oam.[5] <- 0uy
    bus.Ppu.Oam.[6] <- 0uy
    bus.Ppu.Oam.[7] <- 200uy
    idleTo 150 bus
    writeAt bus 0x2001us 0x0Euy |> ignore
    finishLine bus

    runs bus 10 |> should equal [ 0, color 0x21; 100, color 0x31; 108, color 0x21 ]

[<Fact>]
let ``背景を消しているあいだのスプライト 0 は当たらない`` () =
    let bus = newBus 0x1Euy
    putSprite0 bus 130uy
    idleTo 100 bus
    writeAt bus 0x2001us 0x16uy |> ignore
    idleTo 160 bus
    writeAt bus 0x2001us 0x1Euy |> ignore
    snd (Bus.read bus 0x2002us) &&& PpuState.SpriteZeroHit |> should equal 0uy
    finishLine bus
    hit bus |> should equal false

[<Fact>]
let ``背景を消す前に通り過ぎたスプライト 0 は当たる`` () =
    let bus = newBus 0x1Euy
    putSprite0 bus 50uy
    idleTo 100 bus
    writeAt bus 0x2001us 0x16uy |> ignore

    snd (Bus.read bus 0x2002us) &&& PpuState.SpriteZeroHit
    |> should equal PpuState.SpriteZeroHit

// x = 8n のタイルの絵は、ドット 8(n-2)+5 から読む。
// 出典: https://www.nesdev.org/wiki/PPU_rendering
[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(2)>]
let ``背景の絵の表を途中で替えると、読み終えたタイルは前の表のまま`` (start: int) =
    let bus = newBus 0x1Euy
    bus.Ppu.Cycle <- start
    idleTo 100 bus
    let dot = writeAt bus 0x2000us 0x10uy
    finishLine bus

    match runs bus 10 with
    | [ (0, before); (x, after) ] ->
        before |> should equal (color 0x21)
        after |> should equal (color 0x22)
        let first = List.find (fun n -> 8 * (n - 2) + 5 > dot) [ 2..32 ]
        x |> should equal (8 * first)
    | other -> failwithf "%A" other

[<Theory>]
[<InlineData(0x2000us, 0x01uy)>]
[<InlineData(0x2005us, 0xF8uy)>]
[<InlineData(0x2006us, 0x04uy)>]
let ``途中の書き込みでスクロールの先だけが変わると、横の位置は次の行から変わる`` (address: uint16, value: byte) =
    let bus = newBus 0x1Euy
    idleTo 100 bus
    writeAt bus address value |> ignore
    finishLine bus
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x21 ]
    runs bus 11 |> should not' (equal [ 0, color 0x21 ])

[<Theory>]
[<InlineData(0x00uy)>]
[<InlineData(0x80uy)>]
let ``$2006 でスクロールの先が変わったあとの $2000 も、前と同じ値かどうかによらず、書いた行の横の位置は変えない`` (value: byte) =
    let bus = newBus 0x1Euy
    idleTo 100 bus
    writeAt bus 0x2006us 0x04uy |> ignore
    finishLine bus
    idleTo 100 bus
    writeAt bus 0x2000us value |> ignore
    finishLine bus
    finishLine bus
    runs bus 10 |> should equal [ 0, color 0x21 ]
    runs bus 11 |> should equal [ 0, color 0x20 ]
    runs bus 12 |> should equal [ 0, color 0x21 ]

// MMC2・MMC4 は、タイル $FE の絵を読んだ時に CHR のバンクが替わる。
// 出典: https://www.nesdev.org/wiki/MMC2 （CHR banking）
[<Theory>]
[<InlineData(0x2000us, 0x01uy)>]
[<InlineData(0x2000us, 0x09uy)>]
[<InlineData(0x2000us, 0x21uy)>]
[<InlineData(0x2005us, 0xF8uy)>]
[<InlineData(0x2006us, 0x04uy)>]
let ``読むと CHR のバンクが替わるマッパーでは、途中の書き込みまでに読み終えたタイルでバンクが替わっている`` (address: uint16, value: byte) =
    let banked = Array.init 0x20000 (fun a -> byte (a / 0x1000))

    let cart =
        { Header =
            { Mapper = 9
              PrgBanks = 8
              ChrBanks = 16
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x20000
          ChrRom = banked
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus(banked, Vertical)
    ppuBus.Write(0x2004us, 0xFEuy)
    let ppu = PpuState.create ()
    ppu.Scanline <- 10
    ppu.Mask <- 0x1Euy
    let bus = Bus.create cart (Mmc2(Mapper9.initial, Mmc2LatchUnit())) ppu ppuBus
    bus.PpuDeferred <- false
    Bus.write bus 0xB000us 3uy |> ignore
    Bus.write bus 0xC000us 6uy |> ignore
    bus.PpuBus.Peek 0x0000us |> should equal 3uy
    idleTo 100 bus
    writeAt bus address value |> ignore
    bus.PpuBus.Peek 0x0000us |> should equal 6uy

[<Fact>]
let ``画素を描かないコマでも、スプライト 0 の当たりは同じで、画は触らない`` () =
    for x, expected in [ 50uy, true; 130uy, false; 200uy, true ] do
        let bus = newBus 0x1Euy
        bus.PpuBus.SkipPixels <- true
        putSprite0 bus x
        idleTo 100 bus
        writeAt bus 0x2001us 0x16uy |> ignore
        idleTo 160 bus
        writeAt bus 0x2001us 0x1Euy |> ignore
        finishLine bus
        hit bus |> should equal expected
        bus.Ppu.FrameBuffer |> Array.forall (fun c -> c = 0u) |> should equal true

// 横の細かい位置（下 3 bit）は書いた位置から右にだけ効き、粗い位置（上 5 bit）は次の行から効く。
// 出典: https://www.nesdev.org/wiki/PPU_scrolling
[<Theory>]
[<InlineData(0, 3)>]
[<InlineData(3, 0)>]
[<InlineData(1, 6)>]
let ``途中の $2005 は、細かい位置だけが書いた所から右に効く`` (before: int, after: int) =
    let bus = newBus 0x1Euy

    for a in 0x2000us .. 0x23BFus do
        bus.PpuBus.Write(a, 2uy)
        bus.PpuBus.Write(a + 0x0400us, 2uy)

    bus.Ppu.X <- byte before
    idleTo 100 bus
    let dot = writeAt bus 0x2005us (byte (0x40 + after))
    finishLine bus

    let expected =
        [| for x in 0..255 do
               let fine = if x < dot - 2 then before else after
               if (x + fine) % 8 < 4 then color 0x21 else color 0x20 |]

    Array.sub bus.Ppu.FrameBuffer (10 * 256) 256 |> should equal expected
