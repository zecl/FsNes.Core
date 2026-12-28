module FsNes.Core.Tests.Unit.Ppu.PpuSpriteHoldTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

[<Literal>]
let private On = 0x1Euy

[<Literal>]
let private Off = 0x06uy

[<Literal>]
let private Shape = 0xB5uy

/// 絵のあるタイルは 1 と 3 だけで、どの行も 10110101。OAM は (Y, X) の並び。Y はそのまま書く（出るのは Y + 1 から）
let private mkBus (line: int) (cycle: int) (sprites: (int * int) list) =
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

    sprites
    |> List.iteri (fun i (y, x) ->
        ppu.Oam.[i * 4] <- byte y
        ppu.Oam.[i * 4 + 1] <- 1uy
        ppu.Oam.[i * 4 + 2] <- 0uy
        ppu.Oam.[i * 4 + 3] <- byte x)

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

/// 行の終わりまで進めて、画面でスプライトの色になった所を並べる
let private dots (line: int) (b: BusState) =
    let b = until line 257 b
    let color = b.PpuBus.Palette.[0x21]

    [ for px in 0..255 do
          if b.Ppu.FrameBuffer.[line * 256 + px] = color then
              px ]

let private shapeAt (x: int) (skip: int) =
    [ for i in skip..7 do
          if (int Shape >>> (7 - i)) &&& 1 <> 0 then
              x + i - skip ]

[<Fact>]
let ``描いている途中で切ると、残りの点が戻した所から出る`` () =
    let b = mkBus 10 99 [ 9, 100 ] |> mask Off
    let cut = b.Ppu.Cycle + 2
    cut |> should be (greaterThan 100)
    cut |> should be (lessThan 108)
    let b = b |> until 10 150 |> mask On
    let back = b.Ppu.Cycle + 2
    // 画面から消えるのは、絵が止まるより 1 ドット早い
    let before = shapeAt 100 0 |> List.filter (fun px -> px < cut - 1)
    dots 10 b |> should equal (before @ shapeAt back (cut - 100))

[<Fact>]
let ``切っているあいだも X は数えるので、戻したあとに来る体は元の位置に出る`` () =
    let b = mkBus 10 50 [ 9, 200 ] |> mask Off |> until 10 100 |> mask On
    dots 10 b |> should equal (shapeAt 200 0)

[<Fact>]
let ``切っているあいだに X が来た体は、戻した所から全部出る`` () =
    let b = mkBus 10 50 [ 9, 80 ] |> mask Off |> until 10 100 |> mask On
    let back = b.Ppu.Cycle + 2
    dots 10 b |> should equal (shapeAt back 0)

[<Fact>]
let ``1 行で 2 回切っても、前に描いた点は残る`` () =
    let b =
        mkBus 10 50 [ 9, 60; 9, 200 ]
        |> until 10 90
        |> mask Off
        |> until 10 110
        |> mask On

    let b = b |> until 10 130 |> mask Off |> until 10 150 |> mask On
    dots 10 b |> should equal (shapeAt 60 0 @ shapeAt 200 0)

[<Fact>]
let ``2 回目に切っても、ずれて出た体は元の位置に戻らない`` () =
    let b = mkBus 10 50 [ 9, 80; 9, 200 ] |> mask Off |> until 10 100 |> mask On
    let back = b.Ppu.Cycle + 2
    let b = b |> until 10 130 |> mask Off |> until 10 150 |> mask On
    dots 10 b |> should equal (shapeAt back 0 @ shapeAt 200 0)

[<Theory>]
[<InlineData(5)>]
[<InlineData(128)>]
[<InlineData(255)>]
let ``読み直したあとドット 339 の前に切ると、X に関係なく戻した所から出る`` (x: int) =
    let b = mkBus 9 325 [ 9, x ] |> mask Off |> until 10 100 |> mask On
    b.Ppu.Scanline |> should equal 10
    let back = b.Ppu.Cycle + 2
    dots 10 b |> should equal (shapeAt back 0)

[<Fact>]
let ``ドット 339 の後に切ると、X を数える`` () =
    let b = mkBus 9 333 [ 9, 200 ] |> mask Off
    b.Ppu.Scanline |> should equal 9
    let b = b |> until 10 100 |> mask On
    dots 10 b |> should equal (shapeAt 200 0)

[<Fact>]
let ``読み直しの前に切り、終わってから戻すと、前の行で描き残した点が次の行の頭に出る`` () =
    let b = mkBus 9 253 [ 8, 252 ] |> mask Off |> until 9 330 |> mask On
    b.Ppu.Scanline |> should equal 9
    dots 10 b |> should equal (shapeAt 0 4)

[<Fact>]
let ``読み直しの前に戻せば、次の行は普段どおり`` () =
    let b = mkBus 9 100 [ 9, 40 ] |> mask Off |> until 9 240 |> mask On
    let b = until 10 257 b
    let plain = mkBus 9 100 [ 9, 40 ] |> until 10 257

    let row (b: BusState) =
        b.Ppu.FrameBuffer.[10 * 256 .. 10 * 256 + 255]

    row b |> should equal (row plain)

[<Theory>]
[<InlineData(0x16uy)>]
[<InlineData(0x0Euy)>]
let ``片方だけ残せば止まらない`` (layer: byte) =
    let b = mkBus 10 99 [ 9, 100 ]
    let before = Array.copy b.Ppu.SprHeld
    let b = b |> mask layer |> until 10 150 |> mask On
    b.Ppu.SprHeld |> should equal before

[<Fact>]
let ``0 番の体の残りは、戻した所の背景に当たる`` () =
    let hit (solid: bool) =
        let b = mkBus 10 50 [ 9, 80 ]
        let chr = b.PpuBus.Read
        chr 0us |> should equal 0uy
        let b = b |> mask Off |> until 10 100 |> mask On

        if solid then
            Array.fill b.Ppu.BgSrcColorBit 0 b.Ppu.BgSrcColorBit.Length 1uy

        let b = b |> until 10 (b.Ppu.Cycle + 14)
        PpuSprites.settleZeroHit b.Ppu b.PpuBus
        b.Ppu.Status &&& PpuState.SpriteZeroHit <> 0uy

    hit true |> should equal true
    hit false |> should equal false

[<Fact>]
let ``止めたときの読み直しは、A12 の知らせを止めたかどうかを変えない`` () =
    for suppressed in [ false; true ] do
        let b = mkBus 9 300 [ 9, 40; 8, 60 ]
        b.PpuBus.SuppressA12 <- suppressed
        PpuSprites.holdShift b.Ppu b.PpuBus
        b.PpuBus.SuppressA12 |> should equal suppressed

[<Theory>]
[<InlineData(100)>]
[<InlineData(244)>]
[<InlineData(255)>]
[<InlineData(290)>]
let ``選ぶ所を過ぎて戻すと、切る前に選んだ体を今の行で読む。選び直さない`` (cycle: int) =
    // Y = 9 は切る前の行 9 で選ばれる。Y = 13 は切っているあいだに範囲へ入るので選ばれない
    let b = mkBus 9 300 [ 9, 40; 13, 120 ] |> mask Off |> until 13 cycle |> mask On
    b.Ppu.Scanline |> should equal 13
    dots 14 b |> should equal (shapeAt 40 0)

[<Fact>]
let ``行末で戻しても、選んだ体が今の行の範囲を出ていれば出ない`` () =
    let b = mkBus 9 300 [ 9, 40 ] |> mask Off |> until 17 254 |> mask On
    dots 18 b |> should be Empty

[<Theory>]
[<InlineData(0, 0)>]
[<InlineData(8, 1)>]
[<InlineData(16, 2)>]
[<InlineData(24, 3)>]
let ``選んでいる途中で切ると、そこまでに写した体だけ残る`` (later: int, kept: int) =
    // 範囲の外の体は 2 ドット、中の体は 8 ドットかかる
    let sprites = [ for _ in 1..20 -> 200, 0 ] @ [ 9, 40; 9, 80; 9, 120 ]
    let b = mkBus 9 (65 + 2 * 20 + later) sprites |> mask Off |> until 9 244 |> mask On

    dots 10 b
    |> should equal (List.concat (List.truncate kept [ shapeAt 40 0; shapeAt 80 0; shapeAt 120 0 ]))

[<Fact>]
let ``行の頭で切ると、消し終えていない体だけ残る`` () =
    let b =
        mkBus 10 33 [ 9, 40; 9, 60; 9, 80; 9, 100; 9, 120; 9, 140; 9, 160; 9, 180 ]
        |> mask Off

    let gone = ((b.Ppu.Cycle + 4) / 2 + 3) / 4
    gone |> should be (greaterThan 0)
    gone |> should be (lessThan 8)
    let b = b |> until 10 244 |> mask On

    dots 11 b
    |> should equal (List.concat [ for i in gone..7 -> shapeAt (40 + i * 20) 0 ])

let private withTile (tile: byte) (ctrl: byte) (b: BusState) =
    b.Ppu.Oam.[1] <- tile
    b.Ppu.Ctrl <- ctrl
    b

let private ctrl (value: byte) (b: BusState) = Bus.write b 0x2000us value

/// 8x16 のタイル 2 は、上の 8 行が空で、下の 8 行に絵がある
[<Theory>]
[<InlineData(254, false)>]
[<InlineData(300, true)>]
let ``行末で 16 から 8 ドットに変えても、読み終えた体は 16 ドットのまま出る`` (cycle: int, shown: bool) =
    let b = mkBus 19 cycle [ 10, 40 ] |> withTile 2uy 0x20uy
    let b = ctrl 0uy b
    b.Ppu.Cycle |> should be (greaterThanOrEqualTo 256)
    dots 20 b |> should equal (if shown then shapeAt 40 0 else [])

[<Fact>]
let ``行の途中で大きさを変えても、その行の体は前の大きさのまま出る`` () =
    let b = mkBus 20 20 [ 10, 40 ] |> withTile 2uy 0x20uy |> ctrl 0uy
    dots 20 b |> should equal (shapeAt 40 0)

[<Fact>]
let ``行末でスプライトの表を変えても、読み終えた体は前の表の絵で出る`` () =
    let b = mkBus 9 300 [ 9, 40 ] |> ctrl 0x08uy
    dots 10 b |> should equal (shapeAt 40 0)

[<Theory>]
[<InlineData(0x13uy)>]
[<InlineData(0x80uy)>]
let ``大きさと表の変わらない書き込みは、何も取らない`` (value: byte) =
    let b = mkBus 9 300 [ 9, 40 ]
    let before = Array.copy b.Ppu.SprHeld
    let b = ctrl value b
    b.Ppu.SprHeld |> should equal before

/// ライン 0 の 256 の手前まで進めて、点のある所を並べる
let private topDots (b: BusState) =
    let mutable b = b

    while b.Ppu.Scanline <> 0 do
        b <- Bus.write b 0x0000us 0uy

    dots 0 b

let private cutThenPreRender (frame: uint64) (resumeLine: int) (resumeCycle: int) =
    // 範囲に入るのはライン 2〜9。プリレンダーをライン 5 と数えるときだけ出る
    let b = mkBus 2 300 [ 2, 128 ] |> mask Off
    b.Ppu.Scanline <- resumeLine
    b.Ppu.Cycle <- resumeCycle
    b.Ppu.FrameCount <- frame
    mask On b

[<Theory>]
[<InlineData(250, 100)>]
[<InlineData(261, 100)>]
let ``画面の上で切って次のコマの前に戻すと、ライン 0 にスプライトが出る`` (line: int, cycle: int) =
    cutThenPreRender 2UL line cycle |> topDots |> should equal (shapeAt 128 0)

[<Fact>]
let ``1 ドット飛ばすコマでは、初めの点だけ左端に出て、残りは 1 ドット左にずれる`` () =
    cutThenPreRender 3UL 261 100
    |> topDots
    |> should equal (0 :: (shapeAt 127 0 |> List.filter (fun px -> px >= 128)))

[<Fact>]
let ``画面の下まで描いてから垂直帰線で切って戻しても、ライン 0 には出ない`` () =
    let b = mkBus 241 10 [ 239, 40; 0, 80 ] |> mask Off |> until 250 0 |> mask On
    b.Ppu.SprHeld.[32] |> should equal 0uy

[<Theory>]
[<InlineData(252)>]
[<InlineData(253)>]
[<InlineData(254)>]
[<InlineData(255)>]
let ``行を描く直前に戻しても、その行に次の行の体は出ない`` (cycle: int) =
    let b = mkBus 9 100 [ 9, 40 ] |> mask Off
    b.Ppu.Cycle <- cycle
    PpuSprites.resumeShift b.Ppu b.PpuBus
    b.Ppu.Mask <- On
    dots 9 b |> should be Empty

[<Fact>]
let ``選び始める前に戻せば、次の行は選び直す`` () =
    let b = mkBus 9 300 [ 9, 40; 13, 120 ] |> mask Off |> until 13 10 |> mask On
    let plain = mkBus 13 100 [ 9, 40; 13, 120 ]

    let row (b: BusState) =
        (until 14 257 b).Ppu.FrameBuffer.[14 * 256 .. 14 * 256 + 255]

    row b |> should equal (row plain)

[<Fact>]
let ``戻した行でもう 1 回切っても、選んだ体は変わらない`` () =
    let b = mkBus 9 300 [ 9, 40; 13, 120 ] |> mask Off |> until 13 100 |> mask On
    let b = b |> until 13 180 |> mask Off |> until 13 244 |> mask On
    dots 14 b |> should equal (shapeAt 40 0)

[<Theory>]
[<InlineData(0x00uy, 9, false)>]
[<InlineData(0x80uy, 9, true)>]
[<InlineData(0x00uy, 1, true)>]
[<InlineData(0x80uy, 1, false)>]
let ``取っておいた体も、縦の反転で上下が入れ替わる`` (attrs: byte, y: int, shown: bool) =
    // 8x16 のタイル 2 は下の 8 行にだけ絵がある。ライン 10 は、Y = 9 なら上の行、Y = 1 なら下の行
    let b = mkBus 9 300 [ y, 40 ] |> withTile 2uy 0x20uy
    b.Ppu.Oam.[2] <- attrs
    let b = b |> mask Off |> until 9 330 |> mask On
    let b = b |> until 10 10
    dots 10 b |> should equal (if shown then shapeAt 40 0 else [])

[<Fact>]
let ``取っておいた体も、横の反転で左右が入れ替わる`` () =
    let b = mkBus 9 300 [ 9, 40 ]
    b.Ppu.Oam.[2] <- 0x40uy
    let b = b |> mask Off |> until 9 330 |> mask On

    dots 10 b
    |> should equal (shapeAt 40 0 |> List.map (fun px -> 87 - px) |> List.sort)

[<Fact>]
let ``1 体目でも OAM の 0 番でなければ、背景に当たらない`` () =
    let hit (sprites: (int * int) list) =
        let b = mkBus 10 50 sprites |> mask Off |> until 10 100 |> mask On
        Array.fill b.Ppu.BgSrcColorBit 0 b.Ppu.BgSrcColorBit.Length 1uy
        let b = b |> until 10 (b.Ppu.Cycle + 14)
        PpuSprites.settleZeroHit b.Ppu b.PpuBus
        b.Ppu.Status &&& PpuState.SpriteZeroHit <> 0uy

    hit [ 9, 80 ] |> should equal true
    hit [ 200, 0; 9, 80 ] |> should equal false

[<Fact>]
let ``CPU が $2004 を読むと、描画中は置き場を消す $FF、切ったあとは OAM の中身になる`` () =
    let b = mkBus 10 20 [ 9, 40 ]
    Bus.readValue b 0x2004us |> should equal 0xFFuy
    let b = mask Off b |> fun b -> Bus.write b 0x2001us 0uy
    Bus.readValue b 0x2004us |> should equal 9uy
