module FsNes.Core.Tests.Unit.Ppu.PpuOamStartTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 描画中にスプライトを選び始める番地は、ドット 65 の OAMADDR。
// 出典: https://github.com/100thCoin/AccuracyCoin の `Arbitrary Sprite zero` と `Misaligned OAM behavior` の注釈

[<Literal>]
let private Solid = 0xFFuy

/// 背景はどこも不透明で、スプライトのタイル 1 は 8 ドットとも不透明。ライン 9 で選んだ体がライン 10 に出る
let private mkBus (addr: int) (cycle: int) (oam: (int * int list) list) =
    let chr =
        Array.init 0x2000 (fun i -> if i < 0x18 && i &&& 8 = 0 then Solid else 0uy)

    let ppu =
        { PpuState.create () with
            Mask = 0x1Euy
            Scanline = 9
            Cycle = cycle }

    Array.fill ppu.Oam 0 256 0xFFuy

    for at, bytes in oam do
        bytes |> List.iteri (fun i v -> ppu.Oam.[at + i] <- byte v)

    ppu.OamAddr <- byte addr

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

let private until (line: int) (cycle: int) (b: BusState) =
    let mutable b = b

    while b.Ppu.Scanline < line || (b.Ppu.Scanline = line && b.Ppu.Cycle < cycle) do
        b <- Bus.write b 0x0000us 0uy

    b

/// 出た体の左端の X
let private drawn (line: int) (b: BusState) =
    let b = until line 257 b
    let color = b.PpuBus.Palette.[0x21]

    let on px =
        px >= 0 && b.Ppu.FrameBuffer.[line * 256 + px] = color

    [ for px in 0..255 do
          if on px && not (on (px - 1)) then
              px ]

let private hit (b: BusState) =
    (until 10 257 b).Ppu.Status &&& PpuState.SpriteZeroHit <> 0uy

let private overflow (b: BusState) =
    (until 9 260 b).Ppu.Status &&& PpuState.SpriteOverflow <> 0uy

let private sprite (x: int) = [ 9; 1; 0; x ]

[<Fact>]
let ``番地 $80 から選ぶと、$80 の体が 0 番になり、その前の体は出ない`` () =
    let b () =
        mkBus 0x80 20 [ 0, sprite 50; 0x80, sprite 100 ]

    drawn 10 (b ()) |> should equal [ 100 ]
    hit (b ()) |> should equal true

[<Fact>]
let ``始まりの体が範囲の外なら、次の体が出ても 0 番のヒットは立たない`` () =
    let b () =
        mkBus 0x80 20 [ 0, sprite 50; 0x84, sprite 100 ]

    drawn 10 (b ()) |> should equal [ 100 ]
    hit (b ()) |> should equal false

[<Fact>]
let ``番地 $81 から選ぶと、ずれたまま 4 バイトを 1 体として読む`` () =
    let b () = mkBus 0x81 20 [ 0x81, sprite 100 ]
    drawn 10 (b ()) |> should equal [ 100 ]
    hit (b ()) |> should equal true

[<Theory>]
[<InlineData(5, 0x85)>]
[<InlineData(100, 0x84)>]
let ``ずれた体の X が行の範囲に入ればずれたまま進み、外れれば 4 の倍数に戻る`` (x: int, next: int) =
    let tail = if next = 0x84 then 0x88, sprite 150 else next, sprite 150
    mkBus 0x81 20 [ 0x81, sprite x; tail ] |> drawn 10 |> should equal [ x; 150 ]

[<Fact>]
let ``ずれた番地の Y が範囲の外なら、4 の倍数に戻る`` () =
    mkBus 0x81 20 [ 0x84, sprite 100 ] |> drawn 10 |> should equal [ 100 ]

[<Theory>]
[<InlineData(0x00, 9, true)>]
[<InlineData(0x04, 9, false)>]
[<InlineData(0x04, 10, true)>]
[<InlineData(0x81, 9, false)>]
let ``あふれの旗は、始まりの番地から数えて 9 体目で立つ`` (addr: int, count: int, expected: bool) =
    mkBus addr 20 [ for i in 0 .. count - 1 -> i * 4, sprite 100 ]
    |> overflow
    |> should equal expected

[<Fact>]
let ``ずれた並びでも、9 体目であふれの旗が立つ`` () =
    mkBus 0x81 20 [ for i in 0..8 -> 0x81 + i * 4, sprite 5 ]
    |> overflow
    |> should equal true

[<Theory>]
[<InlineData(20, false)>]
[<InlineData(90, true)>]
let ``$2003 が効くのは、ドット 65 より前に書いたときだけ`` (dot: int, fromZero: bool) =
    Bus.write (mkBus 0 dot [ 0, sprite 50; 0x80, sprite 100 ]) 0x2003us 0x80uy
    |> drawn 10
    |> should equal (if fromZero then [ 50; 100 ] else [ 100 ])

[<Fact>]
let ``選んでいる最中の $2004 の書き込みは、始まりの番地を変えない`` () =
    Bus.write (mkBus 0x80 90 [ 0x80, sprite 100 ]) 0x2004us 0uy
    |> drawn 10
    |> should equal [ 100 ]

[<Fact>]
let ``同じ行で 2 回書いても、最初に控えた番地から選ぶ`` () =
    let b = mkBus 0x80 90 [ 0, sprite 50; 0x80, sprite 100; 0xC0, sprite 150 ]
    let b = Bus.write b 0x2003us 0xC0uy
    Bus.write b 0x2003us 0uy |> drawn 10 |> should equal [ 100; 150 ]

[<Fact>]
let ``読み込みの区間の $2004 も、始まりの番地から選んだ体を返す`` () =
    let b = mkBus 0x80 20 [ 0, [ 9; 1; 0; 50 ]; 0x80, [ 8; 1; 0; 100 ] ] |> until 9 325
    PpuSprites.oamOnBus b.Ppu |> should equal 8uy
    b.Ppu.Scanline <- 10
    b.Ppu.Cycle <- 0
    PpuSprites.oamOnBus b.Ppu |> should equal 8uy

[<Fact>]
let ``次の行は、番地 0 から選び直す`` () =
    let b = mkBus 0x80 20 [ 0, sprite 50; 0x80, sprite 100 ]
    let b = until 10 257 b
    drawn 11 b |> should equal [ 50; 100 ]

[<Fact>]
let ``控えた番地は、次のコマの同じ行に残らない`` () =
    let b = mkBus 0x80 20 [ 0, sprite 50; 0x80, sprite 100 ] |> until 10 257
    b.Ppu.Scanline <- 261
    b.Ppu.Cycle <- 250
    let b = until 261 270 b
    b.Ppu.Scanline <- 9
    b.Ppu.Cycle <- 20
    drawn 10 b |> should equal [ 50; 100 ]

[<Fact>]
let ``選んでいる最中に始まった OAM DMA は、その行の始まりの番地を変えない`` () =
    Bus.write (mkBus 0x80 90 [ 0x80, sprite 100 ]) 0x4014us 0x02uy
    |> drawn 10
    |> should equal [ 100 ]

[<Fact>]
let ``2 行続けて途中から選んでも、前の行の体は混ざらない`` () =
    let b =
        mkBus 0x80 20 [ 0x80, sprite 50; 0x84, sprite 100; 0x88, sprite 200; 0xC0, sprite 150 ]
        |> until 10 20

    Bus.write b 0x2003us 0xC0uy |> drawn 11 |> should equal [ 150 ]

[<Fact>]
let ``ドット 260 の $2004 は、始まりの番地から選んだ体の X を返す`` () =
    let b = mkBus 0x80 20 [ 0, sprite 50; 0x80, sprite 100 ] |> until 9 260
    b.Ppu.Cycle |> should be (lessThan 265)
    PpuSprites.oamOnBus b.Ppu |> should equal 100uy

[<Theory>]
[<InlineData(0x2003)>]
[<InlineData(0x2004)>]
[<InlineData(0x4014)>]
let ``選んだあとで描画を切ってから番地を動かしても、その行の始まりは変わらない`` (register: int) =
    let b = mkBus 0 90 [ for i in 0..8 -> i * 4, sprite 100 ]
    Array.blit b.Ppu.Oam 0 b.Ram 0x200 256
    let b = Bus.write b 0x2001us 0x06uy

    Bus.write b (uint16 register) 0x02uy |> overflow |> should equal true

[<Theory>]
[<InlineData(20)>]
[<InlineData(90)>]
let ``描画を切って OAM DMA を走らせた行は、PPU を毎サイクル進めても、まとめて進めても同じ`` (cut: int) =
    let run (deferred: bool) =
        let b = mkBus 0 cut [ for i in 0..8 -> i * 4, sprite 100 ]
        b.PpuDeferred <- deferred
        Array.blit b.Ppu.Oam 0 b.Ram 0x200 256
        let b = Bus.write b 0x2001us 0x06uy
        let b = Bus.write b 0x4014us 0x02uy
        overflow b, Array.copy b.Ppu.SprHeld

    run false |> should equal (run true)

[<Fact>]
let ``描画中の OAM DMA が行をまたいでも、次の行はドット 65 の番地から選ぶ`` () =
    let b = mkBus 0 200 [ for i in 0..63 -> i * 4, [ 10; 1; 0; i * 4 ] ]
    b.PpuDeferred <- false
    let b = Bus.write b 0x4014us 0x02uy
    // ドット 320 から次の行の 65 まで 86 ドット。DMA は 6 ドットに 1 回書いて 4 進めるので、14 回で 56
    let first = drawn 11 b |> List.head
    first |> should equal (86 / 6 * 4)

[<Theory>]
[<InlineData(0x2003, 0x80)>]
[<InlineData(0x2004, 0x00)>]
let ``選び終わったあとの書き込みは、その行の始まりを変えない`` (register: int, value: int) =
    let b =
        mkBus 0 20 [ 0, [ 8; 1; 0; 50 ]; 4, sprite 70; 0x80, sprite 100 ] |> until 9 322

    let b = Bus.write b (uint16 register) (byte value)
    b.Ppu.Scanline |> should equal 9
    b.Ppu.OamAddr |> should not' (equal 0uy)
    PpuSprites.oamOnBus b.Ppu |> should equal 8uy

[<Fact>]
let ``選び終わったあとで番地を動かしても、あふれの旗は始まりから数えたまま`` () =
    let b = mkBus 0 20 [ for i in 0..8 -> 0x80 + i * 4, sprite 100 ] |> until 9 322
    b.Ppu.Status <- b.Ppu.Status &&& ~~~PpuState.SpriteOverflow
    b.Ppu.OamAddr <- 0x84uy
    let expected = b.Ppu.SprHeld |> Array.copy
    PpuSprites.settleOverflow b.Ppu
    b.Ppu.Status &&& PpuState.SpriteOverflow <> 0uy |> should equal true
    b.Ppu.SprHeld |> should equal expected

[<Fact>]
let ``途中で描画を切って行の終わりの手前で戻しても、その行の始まりは残る`` () =
    let b = mkBus 0x80 20 [ 0, [ 9; 1; 0; 50 ]; 0x80, [ 8; 1; 0; 100 ] ] |> until 9 150
    let b = Bus.write b 0x2001us 0x06uy |> until 9 244
    let b = Bus.write b 0x2001us 0x1Euy |> until 9 325
    PpuSprites.oamOnBus b.Ppu |> should equal 8uy
