module FsNes.Core.Tests.Unit.Debug.NametableViewTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// composeNametable は 512x480 の画像を NES の色番号（0-63）で返す。NT0 が左上、NT1 が右上、NT2 が左下、NT3 が右下。
// bit が 0 の画素は背景色 $3F00、それ以外は属性パレットの pal*4+bit の色

[<Literal>]
let Width = 512

// 指定アドレスにだけ値を置いた PPU メモリ覗き見（$0000-$3FFF・ミラーは単純 mask）。
let private makePeek (writes: (int * byte) list) : uint16 -> byte =
    let mem = Array.zeroCreate 0x4000

    for (a, v) in writes do
        mem.[a] <- v

    fun (addr: uint16) -> mem.[int addr &&& 0x3FFF]

// 32 バイトのパレット RAM（$3F00-$3F1F）を作る。
let private paletteWith (entries: (int * byte) list) : byte[] =
    let pal = Array.zeroCreate 32

    for (i, v) in entries do
        pal.[i] <- v

    pal

let private at (x: int) (y: int) (img: byte[]) : byte = img.[y * Width + x]

[<Fact>]
let ``bit!=0 のピクセルは属性パレット pal*4+bit の色になる`` () =
    // NT0(0,0) にタイル 1、属性 0（左上象限 pal=0）、パターンは bit0=1 のみ立てる。
    let peek =
        makePeek
            [ 0x2000, 1uy // NT0 タイル(0,0) = タイル番号 1
              0x23C0, 0uy // 属性(0,0) = 全象限 pal 0
              0x0010, 0x80uy // タイル1 row0 plane0: 左端ピクセル lo=1
              0x0018, 0x00uy ] // タイル1 row0 plane1: hi=0 → bit = 0b01 = 1

    let pal = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy ] // $3F00=0x0F(背景), $3F01=0x21(pal0 色1)
    let img = NametableRender.composeNametable peek 0uy pal

    img |> at 0 0 |> should equal 0x21uy // pixel(0,0): bit=1 → paletteRam[0*4+1]=0x21

[<Fact>]
let ``bit=0 のピクセルは普遍背景色 $3F00 になる`` () =
    let peek = makePeek [ 0x2000, 1uy; 0x23C0, 0uy; 0x0010, 0x80uy; 0x0018, 0x00uy ]

    let pal = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy ]
    let img = NametableRender.composeNametable peek 0uy pal

    img |> at 1 0 |> should equal 0x0Fuy // pixel(1,0): bit=0 → 普遍背景 paletteRam[0]=0x0F

[<Fact>]
let ``Ctrl bit4 が立つと BG パターンテーブル1($1000)から取る`` () =
    // パターンは $1010 にだけ書き、$0010 は 0。ctrl=0x10 で $1010 を読めば bit=1。
    let peek =
        makePeek
            [ 0x2000, 1uy
              0x23C0, 0uy
              0x1010, 0x80uy // タイル1 row0 plane0 @ パターンテーブル1
              0x1018, 0x00uy ]

    let pal = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy ]
    let img = NametableRender.composeNametable peek 0x10uy pal

    img |> at 0 0 |> should equal 0x21uy // $1010 を読めていれば bit=1 → 0x21

[<Fact>]
let ``属性の右上象限が pal を選ぶ`` () =
    // tileX=2,tileY=0 は属性バイト(0,0)の右上象限（shift=2 → bits[3:2]）。
    // attr=0x08 → TR=0b10=pal2。タイル2 を置き bit=1 にする。
    let peek =
        makePeek
            [ 0x2002, 2uy // NT0 タイル(2,0) = タイル番号 2
              0x23C0, 0x08uy // 属性: 右上象限 pal=2
              0x0020, 0x80uy // タイル2 row0 plane0（2*16=0x20）
              0x0028, 0x00uy ]

    let pal = paletteWith [ 0x00, 0x0Fuy; 0x09, 0x3Cuy ] // paletteRam[2*4+1]=index9
    let img = NametableRender.composeNametable peek 0uy pal

    img |> at 16 0 |> should equal 0x3Cuy // pixel(16,0)=タイル(2,0)左端: pal2,bit1 → 0x3C

[<Fact>]
let ``NT3 は右下原点(256,240)に配置される`` () =
    let peek =
        makePeek
            [ 0x2C00, 1uy // NT3(base $2C00) タイル(0,0)
              0x2FC0, 0uy // NT3 属性(0,0)
              0x0010, 0x80uy
              0x0018, 0x00uy ]

    let pal = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy ]
    let img = NametableRender.composeNametable peek 0uy pal

    img |> at 256 240 |> should equal 0x21uy // NT3 の(0,0)が(256,240)に出る

[<Fact>]
let ``出力サイズは 512x480`` () =
    let img = NametableRender.composeNametable (makePeek []) 0uy (Array.zeroCreate 32)
    img.Length |> should equal (512 * 480)

// T/V は描画の途中や $2006 で変わるので使わず、$2005 と $2000 の値から左上を求める

[<Fact>]
let ``scrollRect 全ゼロは原点`` () =
    NametableRender.scrollRect 0uy 0uy 0uy |> should equal (0, 0, 0, 0)

[<Fact>]
let ``scrollRect は ScrollX/ScrollY をそのまま画素オフセットにする`` () =
    NametableRender.scrollRect 100uy 50uy 0uy |> should equal (100, 50, 0, 0)
    NametableRender.scrollRect 13uy 7uy 0uy |> should equal (13, 7, 0, 0)

[<Fact>]
let ``scrollRect は Ctrl(2000) のネームテーブル選択ビットを ntX/ntY に出す`` () =
    NametableRender.scrollRect 0uy 0uy 0x01uy |> should equal (0, 0, 1, 0) // bit0 = ntX
    NametableRender.scrollRect 0uy 0uy 0x02uy |> should equal (0, 0, 0, 1) // bit1 = ntY
    NametableRender.scrollRect 0uy 0uy 0x03uy |> should equal (0, 0, 1, 1)
    // Ctrl の上位ビット（BG パターン等）は無視する。
    NametableRender.scrollRect 0uy 0uy 0x1Cuy |> should equal (0, 0, 0, 0)

[<Fact>]
let ``scrollRect 境界: ScrollX=255 ScrollY=239`` () =
    NametableRender.scrollRect 255uy 239uy 0uy |> should equal (255, 239, 0, 0)

// ライン途中で CHR を替えるゲームは、止めた瞬間の CHR だけでは上下どちらかの絵が崩れる。
// v は loopy の並び（fineY<<12 | NT<<10 | coarseY<<5 | coarseX）

let private vOf (nt: int) (coarseY: int) (fineY: int) =
    (fineY <<< 12) ||| (nt <<< 10) ||| (coarseY <<< 5)

[<Fact>]
let ``rowSources はラインの v から NT と行を引き、横隣・縦隣・斜めも同じラインで埋める`` () =
    let rows = NametableRender.rowSources (fun l -> if l = 7 then vOf 0 1 3 else -1)
    let py = 1 * 8 + 3

    rows.[0 * 240 + py] |> should equal 7
    rows.[1 * 240 + py] |> should equal 7
    rows.[2 * 240 + py] |> should equal 7
    rows.[3 * 240 + py] |> should equal 7
    rows.[0 * 240 + py + 1] |> should equal -1

[<Fact>]
let ``rowSources は隣の NT より、その NT を映したラインを先に使う`` () =
    // ライン 0 は NT0 の 0 行目、ライン 5 は NT1 の 0 行目を映した。NT1 の 0 行目はライン 5
    let rows =
        NametableRender.rowSources (fun l ->
            match l with
            | 0 -> vOf 0 0 0
            | 5 -> vOf 1 0 0
            | _ -> -1)

    rows.[0 * 240] |> should equal 0
    rows.[1 * 240] |> should equal 5

[<Fact>]
let ``composeNametable は控えを使わず、止めた瞬間の CHR で全面を描く`` () =
    let peek = makePeek [ 0x2000, 1uy; 0x23C0, 0uy; 0x0010, 0x80uy ]
    let pal = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy ]

    NametableRender.composeNametable peek 0uy pal |> at 0 0 |> should equal 0x21uy

// 1KB ごとに中身の違う CHR（バンク k の先頭バイトが k）
let private chr8k () =
    Array.init 0x2000 (fun i -> if i % 0x400 = 0 then byte (i / 0x400) else 0uy)

[<Fact>]
let ``PeekCaptured は控えたときの CHR バンクで読み、あとで替えたバンクの影響を受けない`` () =
    let bus = PpuBus(chr8k (), Vertical)
    bus.CaptureLines <- true
    bus.SetChrBanks [| 0x1C00; 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00 |]
    bus.CaptureLine(10, 0x1234us, 0x1000us)
    bus.SetChrBanks [| 0; 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00 |]

    bus.PeekCaptured(10, 0x0000us) |> should equal 7uy
    bus.Peek 0x0000us |> should equal 0uy
    bus.CapturedV 10 |> should equal 0x1234
    bus.CapturedBgBase 10 |> should equal 0x1000us

[<Fact>]
let ``CapturedV は描いていないラインに -1 を返し、途中で止めたら下のラインは 1 つ前のフレームの控えを返す`` () =
    let bus = PpuBus(chr8k (), Vertical)
    bus.CaptureLines <- true

    bus.CapturedV 0 |> should equal -1

    // 1 フレーム目: 0 と 100 を描いた
    bus.CaptureLine(0, 0x0001us, 0us)
    bus.CaptureLine(100, 0x0002us, 0us)
    // 2 フレーム目: 0 だけ描いて止めた
    bus.CaptureLine(0, 0x0003us, 0us)

    bus.CapturedV 0 |> should equal 0x0003
    bus.CapturedV 100 |> should equal 0x0002

    // 3 フレーム目: 0 だけ描いた。100 は 2 つ前のフレームの控えなので使わない
    bus.CaptureLine(0, 0x0004us, 0us)

    bus.CapturedV 100 |> should equal -1

// パレットは $3F00=0x0F（背景）、pal0 の色 1=0x21、pal1 の色 2=0x16

let private pal3 = paletteWith [ 0x00, 0x0Fuy; 0x01, 0x21uy; 0x06, 0x16uy ]

// 先頭 1KB を除いて空の 8KB CHR に、addr の 1 バイトだけ立てる
let private chrWith (writes: (int * byte) list) =
    let chr = Array.zeroCreate<byte> 0x2000

    for (a, v) in writes do
        chr.[a] <- v

    chr

let private banksAt (slot0: int) =
    [| slot0; 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00 |]

[<Fact>]
let ``composeFromLines は控えのある行をそのラインの CHR で、無い行を止めた瞬間の CHR で描く`` () =
    // タイル 1 の 0 行目の左端: スロット 0 を $1C00 にすると bit=1、$0000 だと 0
    let bus = PpuBus(chrWith [ 0x1C10, 0x80uy ], Vertical)
    bus.Write(0x2000us, 1uy)
    bus.Write(0x2020us, 1uy)
    bus.CaptureLines <- true
    bus.SetChrBanks(banksAt 0x1C00)
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    bus.SetChrBanks(banksAt 0)

    let img = NametableRender.composeFromLines bus 0uy pal3

    img |> at 0 0 |> should equal 0x21uy
    img |> at 0 8 |> should equal 0x0Fuy

[<Fact>]
let ``composeFromLines は控えたラインの CHR スロットと BG パターンテーブルで引き直す`` () =
    let bus = PpuBus(chrWith [ 0x1C10, 0x80uy ], Vertical)
    bus.Write(0x2000us, 1uy)
    bus.CaptureLines <- true
    // BG パターンテーブル $1000 のタイル 1 はスロット 4（$1010）。スロット 4 を $1C00 に向けておく
    bus.SetChrBanks [| 0; 0x400; 0x800; 0xC00; 0x1C00; 0x1400; 0x1800; 0x1C00 |]
    bus.CaptureLine(0, 0x0000us, 0x1000us)
    bus.SetChrBanks(banksAt 0)

    NametableRender.composeFromLines bus 0uy pal3 |> at 0 0 |> should equal 0x21uy
    // 控えの無い行（タイル行 1）は止めた瞬間の状態で引く
    NametableRender.composeNametable bus.Peek 0uy pal3
    |> at 0 0
    |> should equal 0x0Fuy

[<Fact>]
let ``composeFromLines はフェッチした画素があれば、その画素で描く`` () =
    // CHR はどこも空。フェッチした画素だけが色を持つ（MMC2/4 のラッチや ext-attr の結果がここに入る）
    let bus = PpuBus(chrWith [], Vertical)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    let colorBit = Array.zeroCreate<byte> 264
    let srcPal = Array.zeroCreate<byte> 264
    colorBit.[0] <- 2uy
    srcPal.[0] <- 1uy
    bus.CaptureFetched(0, colorBit, srcPal)

    let img = NametableRender.composeFromLines bus 0uy pal3

    img |> at 0 0 |> should equal 0x16uy
    img |> at 1 0 |> should equal 0x0Fuy

[<Fact>]
let ``composeFromLines はラインの coarse X から、どのタイルをフェッチしたかを引く`` () =
    // v の coarse X = 5。フェッチの 0 枚目は NT0 のタイル 5、31 枚目は折り返して NT1 のタイル 4
    let bus = PpuBus(chrWith [], Horizontal)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0005us, 0x0000us)
    let colorBit = Array.zeroCreate<byte> 264
    let srcPal = Array.zeroCreate<byte> 264
    colorBit.[0] <- 1uy
    colorBit.[31 * 8] <- 2uy
    srcPal.[31 * 8] <- 1uy
    bus.CaptureFetched(0, colorBit, srcPal)

    let img = NametableRender.composeFromLines bus 0uy pal3

    img |> at (5 * 8) 0 |> should equal 0x21uy
    // 水平ミラーで NT0 と NT1 は同じメモリなので、NT0 のタイル 4 にも 31 枚目の画素を使う
    img |> at (4 * 8) 0 |> should equal 0x16uy
    img |> at (256 + 4 * 8) 0 |> should equal 0x16uy

[<Fact>]
let ``composeFromLines は割り当てが違う隣の NT に、フェッチした画素を使わない`` () =
    let bus = PpuBus(chrWith [], Vertical)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0005us, 0x0000us)
    let colorBit = Array.zeroCreate<byte> 264
    colorBit.[31 * 8] <- 1uy
    bus.CaptureFetched(0, colorBit, Array.zeroCreate 264)

    let img = NametableRender.composeFromLines bus 0uy pal3

    // 垂直ミラーで NT0 と NT1 は別のメモリ。31 枚目は NT1 のタイル 4 で、NT0 のタイル 4 ではない
    img |> at (256 + 4 * 8) 0 |> should equal 0x21uy
    img |> at (4 * 8) 0 |> should equal 0x0Fuy

[<Fact>]
let ``composeFromLines は控えたラインの NT の割り当てでタイル番号を読む`` () =
    // CIRAM bank 1 の先頭だけタイル 1。控えたときは全面が bank 1、止めた瞬間は全面が bank 0
    let bus = PpuBus(chrWith [ 0x0010, 0x80uy ], SingleScreenUpper)
    bus.Write(0x2000us, 1uy)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    bus.SetMirror SingleScreenLower

    NametableRender.composeFromLines bus 0uy pal3 |> at 0 0 |> should equal 0x21uy

    NametableRender.composeNametable bus.Peek 0uy pal3
    |> at 0 0
    |> should equal 0x0Fuy

[<Fact>]
let ``composeFromLines は ext-attr のラインで、ExRAM の CHR バンクとパレットを使う`` () =
    // ExRAM の先頭 = pal 1 / 4KB バンク 1。タイル 1 の 0 行目は $1010（plane 0）と $1018（plane 1）
    let bus = PpuBus(chrWith [ 0x1018, 0x80uy ], Vertical)
    bus.Write(0x2000us, 1uy)
    let exRam = Array.zeroCreate<byte> 1024
    exRam.[0] <- 0x41uy
    bus.SetExGraphics(true, exRam)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0000us, 0x0000us)

    // フェッチしていない画素なので、当てにならない印が立つ
    NametableRender.composeFromLines bus 0uy pal3
    |> at 0 0
    |> should equal (0x16uy ||| NametableRender.Unreliable)

[<Fact>]
let ``composeFromLines は ext-attr でないラインと、ext-attr でもフェッチした画素には印を立てない`` () =
    let bus = PpuBus(chrWith [ 0x1018, 0x80uy ], Vertical)
    bus.Write(0x2000us, 1uy)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0000us, 0x0000us)

    NametableRender.composeFromLines bus 0uy pal3
    |> at 0 0
    |> should be (lessThan NametableRender.Unreliable)

    let exRam = Array.zeroCreate<byte> 1024
    bus.SetExGraphics(true, exRam)
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    bus.CaptureFetched(0, Array.create 264 2uy, Array.create 264 1uy)

    NametableRender.composeFromLines bus 0uy pal3
    |> at 0 0
    |> should be (lessThan NametableRender.Unreliable)

[<Fact>]
let ``HasFetched はフェッチの控えが、同じフレームの CaptureLine と組のときだけ真`` () =
    let bus = PpuBus(chrWith [], Vertical)
    bus.CaptureLines <- true
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    bus.HasFetched 0 |> should equal false
    bus.CaptureFetched(0, Array.zeroCreate 264, Array.zeroCreate 264)
    bus.HasFetched 0 |> should equal true
    // 次のフレームで頭だけ控え、フェッチの前に止めた
    bus.CaptureLine(0, 0x0000us, 0x0000us)
    bus.HasFetched 0 |> should equal false
