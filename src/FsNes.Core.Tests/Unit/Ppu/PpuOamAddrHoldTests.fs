module FsNes.Core.Tests.Unit.Ppu.PpuOamAddrHoldTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 選んだ 8 体の置き場には読み書きの番地が 1 つあり、描画を切ると止まって、戻すとそこから続く。
// 出典: https://github.com/100thCoin/AccuracyCoin の `Frozen OAM2 Increment` と `Misaligned OAM2 Address` の注釈

[<Literal>]
let private On = 0x1Euy

[<Literal>]
let private Off = 0x06uy

[<Literal>]
let private Shape = 0xB5uy

/// 絵のあるタイルは 1 と 3。1 は右に寄せた位置、3 は「Y の 3 を全部の欄に読んだとき」だけ出る
let private mkBus (line: int) (cycle: int) (oam: int list) =
    let chr =
        Array.init 0x2000 (fun i ->
            if i >= 0x10 && i < 0x18 || i >= 0x30 && i < 0x38 then
                Shape
            else
                0uy)

    let ppu =
        { PpuState.create () with
            Mask = On
            Scanline = line
            Cycle = cycle }

    Array.fill ppu.Oam 0 256 0xFFuy
    oam |> List.iteri (fun i v -> ppu.Oam.[i] <- byte v)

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

    let ppuBus = PpuBus(chr, Horizontal)

    for i in 0..31 do
        ppuBus.Write(0x3F00us + uint16 i, (if i > 16 then 0x21uy else 0x0Fuy))

    Bus.create cart Nrom ppu ppuBus

let private mask (value: byte) (b: BusState) = Bus.write b 0x2001us value

let private until (line: int) (cycle: int) (b: BusState) =
    let mutable b = b

    while b.Ppu.Scanline < line || (b.Ppu.Scanline = line && b.Ppu.Cycle < cycle) do
        b <- Bus.write b 0x0000us 0uy

    b

let private dots (line: int) (b: BusState) =
    let b = until line 257 b
    let color = b.PpuBus.Palette.[0x21]

    [ for px in 0..255 do
          if b.Ppu.FrameBuffer.[line * 256 + px] = color then
              px ]

let private shapeAt (x: int) =
    [ for i in 0..7 do
          if (int Shape >>> (7 - i)) &&& 1 <> 0 then
              x + i ]

let private bodies (n: int) =
    [ for i in 0 .. n - 1 do
          yield! [ 3; 1; 0; 100 + i * 10 ] ]

let private cutAndBack (cut: int) (oam: int list) =
    mkBus 4 cut oam |> mask Off |> until 6 251 |> mask On

/// 番地が満杯で止まっていれば、どの体も「Y の 3 を全部の欄に読んだ体」になる。
/// 1 周して 0 番に着いただけなら、そうなるのは最後の 1 体だけで、手前の体は別の欄を読む
let private slotXs (b: BusState) =
    let b = until 7 0 b
    [ for i in 0..7 -> int b.Ppu.SprHeld.[i] ]

[<Fact>]
let ``8 体そろって番地が止まったまま読み直すと、どの欄も置き場の 0 番になる`` () =
    let b = bodies 8 |> cutAndBack 200
    slotXs b |> should equal (List.replicate 8 3)
    dots 7 b |> should equal (shapeAt 3)

[<Fact>]
let ``7 体なら番地は止まらず、切った所から先の空きを読む`` () =
    let xs = bodies 7 |> cutAndBack 200 |> slotXs
    xs.Head |> should equal 0xFF
    xs |> List.last |> should equal 3

[<Fact>]
let ``8 体そろう前に切ると、番地は途中の体を指したままで、そこから読む`` () =
    let xs = bodies 8 |> cutAndBack 100 |> slotXs
    xs |> should not' (contain 100)
    xs.Head |> should not' (equal 3)
    xs |> List.last |> should equal 3

[<Theory>]
[<InlineData(322, 3)>]
[<InlineData(332, 3)>]
[<InlineData(333, 100)>]
let ``読み終わりで番地が 1 周しても止まり、ドット 339 を描画中に過ぎると解ける`` (cut: int, x: int) =
    let b = mkBus 4 cut (bodies 1) |> mask Off |> until 6 251 |> mask On
    (slotXs b).Head |> should equal x

[<Fact>]
let ``ドット 255 の前に戻せば、番地は 0 に戻っている`` () =
    let b = mkBus 4 200 (bodies 8) |> mask Off |> until 6 240 |> mask On
    dots 7 b |> should contain 100

[<Fact>]
let ``ずれて読んでも置き場の中身は変わらず、番地が 0 に戻れば元の 8 体が出る`` () =
    let b =
        bodies 8 |> cutAndBack 200 |> until 6 300 |> mask Off |> until 7 244 |> mask On

    dots 8 b
    |> should equal (List.concat [ for i in 0..7 -> shapeAt (100 + i * 10) ])

let private numbered =
    [ for i in 0..7 do
          yield! [ i; i * 0x20 + 1; i * 0x20 + 2; i * 0x20 + 3 ] ]

[<Fact>]
let ``読み直しの途中で切って戻すと、番地が進まなかった分だけ手前を指す`` () =
    let b = mkBus 7 261 numbered |> mask Off |> until 7 279 |> mask On |> until 7 327
    Bus.readValue b 0x2004us |> should equal 0x06uy

[<Fact>]
let ``切らなければ、行末の $2004 は置き場の 0 番`` () =
    let b = mkBus 7 264 numbered |> until 7 327
    Bus.readValue b 0x2004us |> should equal 0x00uy

[<Fact>]
let ``番地のずれは、次の行には残らない`` () =
    let b = mkBus 7 261 numbered |> mask Off |> until 7 279 |> mask On |> until 8 327
    Bus.readValue b 0x2004us |> should equal 0x01uy

[<Fact>]
let ``番地のずれは、次のコマの同じ行にも残らない`` () =
    let mutable b =
        mkBus 7 261 numbered
        |> mask Off
        |> until 7 279
        |> mask On
        |> until PpuState.PreRenderScanline 330

    while b.Ppu.Scanline <> 0 do
        b <- Bus.write b 0x0000us 0uy

    Bus.readValue (until 7 327 b) 0x2004us |> should equal 0x00uy

[<Theory>]
[<InlineData(252, 0)>]
[<InlineData(249, 0)>]
[<InlineData(246, 1)>]
[<InlineData(240, 1)>]
let ``ドット 256 に間に合わずに戻した行は、縦に進まない`` (back: int, rows: int) =
    let b = mkBus 4 1 []
    b.Ppu.V <- 0x1005us
    b.Ppu.T <- 0x000Aus
    let b = b |> until 4 200 |> mask Off |> until 4 back |> mask On |> until 5 0
    b.Ppu.V >>> 12 |> int |> should equal (1 + rows)
