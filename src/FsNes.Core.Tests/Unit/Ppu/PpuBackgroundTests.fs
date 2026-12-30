module FsNes.Core.Tests.Unit.Ppu.PpuBackgroundTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private mkBus () = PpuBus([||], Horizontal)

[<Fact>]
let ``nametableAddr は下位 12 bit を抽出し $2000 を加算する`` () =
    PpuBackground.nametableAddr 0x0000us |> should equal 0x2000us
    PpuBackground.nametableAddr 0x0FFFus |> should equal 0x2FFFus
    // v = $7AB3 → 下位 12 bit は $0AB3（fine Y は落ちる）
    PpuBackground.nametableAddr 0x7AB3us |> should equal 0x2AB3us

[<Fact>]
let ``attributeAddr は coarse X=0 coarse Y=0 で $23C0 を指す`` () =
    PpuBackground.attributeAddr 0x0000us |> should equal 0x23C0us

[<Fact>]
let ``attributeAddr は coarse X=4 coarse Y=0 で $23C1 を指す`` () =
    // coarseX=4 → X>>2 = 1 列目
    PpuBackground.attributeAddr 0x0004us |> should equal 0x23C1us

[<Fact>]
let ``attributeAddr は coarse X=0 coarse Y=4 で $23C8 を指す`` () =
    // coarseY=4 → Y>>2 = 1 行目 → +8
    PpuBackground.attributeAddr 0x0080us |> should equal 0x23C8us

[<Fact>]
let ``attributePalette は左上象限の正しい 2 bit を抽出する`` () =
    // coarseX=0, coarseY=0 → shift=0 → bits [1:0]
    PpuBackground.attributePalette 0x0000us 0b11_10_01_00uy |> should equal 0uy

[<Fact>]
let ``attributePalette は右上象限の正しい 2 bit を抽出する`` () =
    // coarseX=2, coarseY=0 → shift=2 → bits [3:2]
    PpuBackground.attributePalette 0x0002us 0b11_10_01_00uy |> should equal 1uy

[<Fact>]
let ``attributePalette は左下象限の正しい 2 bit を抽出する`` () =
    // coarseX=0, coarseY=2 → shift=4 → bits [5:4]
    PpuBackground.attributePalette 0x0040us 0b11_10_01_00uy |> should equal 2uy

[<Fact>]
let ``attributePalette は右下象限の正しい 2 bit を抽出する`` () =
    // coarseX=2, coarseY=2 → shift=6 → bits [7:6]
    PpuBackground.attributePalette 0x0042us 0b11_10_01_00uy |> should equal 3uy

[<Fact>]
let ``patternRowAddr は PPUCTRL bit4 = 0 のとき $0000 base を使う`` () =
    PpuBackground.patternRowAddr 0x00uy 0x01uy 0 0 |> should equal 0x0010us

[<Fact>]
let ``patternRowAddr は PPUCTRL bit4 = 1 のとき $1000 base を使う`` () =
    // 背景の表を選ぶのは bit4（bit3 はスプライト用）
    PpuBackground.patternRowAddr 0x10uy 0x01uy 0 0 |> should equal 0x1010us

[<Fact>]
let ``patternRowAddr は high bitplane に 8 を加算する`` () =
    PpuBackground.patternRowAddr 0x00uy 0x00uy 0 1 |> should equal 0x0008us

[<Fact>]
let ``patternRowAddr は row offset を加算する`` () =
    PpuBackground.patternRowAddr 0x00uy 0x00uy 3 0 |> should equal 0x0003us

[<Fact>]
let ``incrementCoarseX は通常どおりインクリメントする`` () =
    PpuBackground.incrementCoarseX 0x0001us |> should equal 0x0002us

[<Fact>]
let ``incrementCoarseX は 31 でラップし nametable horizontal bit をトグルする`` () =
    // $001F は coarseX=31・NT0
    PpuBackground.incrementCoarseX 0x001Fus |> should equal 0x0400us

[<Fact>]
let ``incrementCoarseX は NT1 のとき NT0 へトグルして戻す`` () =
    // $041F は coarseX=31・NT1
    PpuBackground.incrementCoarseX 0x041Fus |> should equal 0x0000us

[<Fact>]
let ``incrementFineY は fine Y を通常どおりインクリメントする`` () =
    PpuBackground.incrementFineY 0x0000us |> should equal 0x1000us

[<Fact>]
let ``incrementFineY は fine Y をオーバーフローさせ coarse Y をインクリメントする`` () =
    // $7000 は fineY=7・coarseY=0。$0020 は coarseY=1
    PpuBackground.incrementFineY 0x7000us |> should equal 0x0020us

[<Fact>]
let ``incrementFineY は coarse Y=29 でラップし NT vertical をトグルする`` () =
    // fineY=7・coarseY=29・NT0
    let v = 0x7000us ||| (29us <<< 5) // = $73A0
    let result = PpuBackground.incrementFineY v
    result &&& 0x7FE0us |> should equal 0x0800us

[<Fact>]
let ``incrementFineY は coarse Y=31 で NT トグルなしにラップする`` () =
    // coarseY=31 は画面に出ない行
    let v = 0x7000us ||| (31us <<< 5) // $73E0
    let result = PpuBackground.incrementFineY v
    result &&& 0x7FE0us |> should equal 0x0000us

[<Fact>]
let ``copyHorizontal は coarseX と NT horizontal を t から v へコピーする`` () =
    // 0x041F は水平の成分（coarseX と NT の水平）
    let t = 0x041Fus
    let v = 0x7BE0us
    let result = PpuBackground.copyHorizontal v t
    result &&& 0x041Fus |> should equal 0x041Fus // t の水平成分
    result &&& ~~~0x041Fus |> should equal (0x7BE0us &&& ~~~0x041Fus) // v の非水平成分

[<Fact>]
let ``copyVertical は coarseY・fine Y・NT vertical を t から v へコピーする`` () =
    // 0x7BE0 は垂直の成分（fineY・coarseY・NT の垂直）
    let t = 0x7BE0us
    let v = 0x041Fus
    let result = PpuBackground.copyVertical v t
    result &&& 0x7BE0us |> should equal 0x7BE0us // t の垂直成分
    result &&& ~~~0x7BE0us |> should equal (0x041Fus &&& ~~~0x7BE0us) // v の非垂直成分

[<Fact>]
let ``renderScanline は BG disabled のとき scanline を背景色で埋める`` () =
    let bus = PpuBus([||], Horizontal)
    // 背景色 $3F00 に $0F（黒）を置く
    bus.Write(0x3F00us, 0x0Fuy)

    let state =
        { PpuState.create () with
            Mask = 0x00uy
            Scanline = 0 }

    let state' = PpuBackground.renderScanline state bus
    state'.FrameBuffer.[0] |> should equal Palette.nesColors.[0x0F]
    state'.FrameBuffer.[128] |> should equal Palette.nesColors.[0x0F]
    state'.FrameBuffer.[255] |> should equal Palette.nesColors.[0x0F]

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``renderScanline は BG を消した行で、前の行の不透明を残さない`` (skipPixels: bool) =
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0] <- 0xFFuy
    let bus = PpuBus(chr, Horizontal)

    let shown =
        PpuBackground.renderScanline
            { PpuState.create () with
                Mask = 0x0Auy
                Scanline = 0 }
            bus

    shown.BgLine |> should equal (Array.create 256 1uy)

    bus.SkipPixels <- skipPixels

    let hidden =
        PpuBackground.renderScanline
            { shown with
                Mask = 0x14uy
                Scanline = 1 }
            bus

    hidden.BgLine |> should equal (Array.zeroCreate<byte> 256)

[<Fact>]
let ``renderScanline は BG enabled のとき framebuffer に pixel を書き込む`` () =
    // タイル 0 の 1 行目は、どの画素も色 1
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0] <- 0xFFuy // プレーン 0
    chr.[8] <- 0x00uy // プレーン 1
    let bus = PpuBus(chr, Horizontal)
    // ネームテーブルの先頭にタイル 0
    bus.Write(0x2000us, 0x00uy)
    // パレット 0 の色 1 は $16
    bus.Write(0x3F01us, 0x16uy)

    let state =
        { PpuState.create () with
            Mask = 0x08uy // 背景だけ出す
            Scanline = 0
            V = 0x0000us } // fineY=0

    let state' = PpuBackground.renderScanline state bus
    // px=0〜7 は左端を隠す設定で背景色になるので、px=8 を見る
    state'.FrameBuffer.[8] |> should equal Palette.nesColors.[0x16]

[<Fact>]
let ``renderScanline は tile 境界をまたいでサンプリングし fine X scroll を適用する`` () =
    // 2 列目（px16〜23）のタイルの左端だけに色 1 を置く。fineX=3 なら px13 に出る
    let chr = Array.zeroCreate<byte> 0x2000
    // タイル 1 の 1 行目は、左端の 1 画素だけ色 1
    chr.[0x10] <- 0x80uy
    chr.[0x18] <- 0x00uy
    let bus = PpuBus(chr, Horizontal)
    // 2 列目（$2002）だけタイル 1。0・1 列目は空
    bus.Write(0x2002us, 0x01uy)
    bus.Write(0x3F01us, 0x16uy)

    bus.Write(0x3F00us, 0x0Fuy)
    let bgColor = Palette.nesColors.[0x0F]

    let state =
        { PpuState.create () with
            Mask = 0x08uy // 背景だけ出す
            Scanline = 0
            V = 0x0000us
            X = 3uy } // fine X = 3

    let state' = PpuBackground.renderScanline state bus

    state'.FrameBuffer.[13] |> should equal Palette.nesColors.[0x16]
    // px16 には 2 列目のタイルの空いた画素が来る
    state'.FrameBuffer.[16] |> should equal bgColor

[<Fact>]
let ``renderScanline は左端 8 画素を隠す設定なら背景色で塗り、隠さない設定なら絵を描く`` () =
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0x10] <- 0xFFuy
    let bus = PpuBus(chr, Horizontal)
    bus.Write(0x2000us, 0x01uy)
    bus.Write(0x2001us, 0x01uy)
    bus.Write(0x3F01us, 0x16uy)
    bus.Write(0x3F00us, 0x0Fuy)
    let bgColor = Palette.nesColors.[0x0F]
    let tileColor = Palette.nesColors.[0x16]

    let render mask =
        PpuBackground.renderScanline
            { PpuState.create () with
                Mask = mask
                Scanline = 0
                V = 0x0000us }
            bus

    let clipped = render 0x08uy
    clipped.FrameBuffer.[0..7] |> should equal (Array.create 8 bgColor)
    clipped.FrameBuffer.[8..15] |> should equal (Array.create 8 tileColor)
    clipped.BgLine.[0..7] |> should equal (Array.create 8 1uy)

    let shown = render (0x08uy ||| PpuState.MaskBgLeftClip)
    shown.FrameBuffer.[0..15] |> should equal (Array.create 16 tileColor)

[<Fact>]
let ``renderScanline: BG オフでも SPR オンなら fineY を進める`` () =
    // 進まないと、上下にスクロールする画面の端が 1 ラインずれてちらつく
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)

    let state =
        { PpuState.create () with
            Mask = PpuState.MaskSprEnable // BG オフ・スプライトのみ
            Scanline = 0
            V = 0x0000us // fineY=0
            T = 0x0000us }

    let state' = PpuBackground.renderScanline state bus
    // $1000 は fineY=1
    state'.V |> should equal 0x1000us

[<Fact>]
let ``renderScanline: BG/SPR 両方オフなら V を進めない`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)

    let state =
        { PpuState.create () with
            Mask = 0uy
            Scanline = 0
            V = 0x0000us
            T = 0x0000us }

    let state' = PpuBackground.renderScanline state bus
    state'.V |> should equal 0x0000us

[<Fact>]
let ``renderScanline は fine X = 0 のとき tile の整列を保つ`` () =
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0x10] <- 0x80uy // タイル 1 行 0 左端 color=1
    chr.[0x18] <- 0x00uy
    let bus = PpuBus(chr, Horizontal)
    bus.Write(0x2002us, 0x01uy)
    bus.Write(0x3F01us, 0x16uy)

    let state =
        { PpuState.create () with
            Mask = 0x08uy
            Scanline = 0
            V = 0x0000us
            X = 0uy }

    let state' = PpuBackground.renderScanline state bus
    state'.FrameBuffer.[16] |> should equal Palette.nesColors.[0x16]

[<Fact>]
let ``renderScanline ext-attr: per-tile で ExRAM の CHR bank+palette を供給`` () =
    // CHR のバンク 1 にだけ絵を置く。拡張属性が使われなければ、バンク 0 は空なので背景色になる
    let chr = Array.zeroCreate<byte> 0x40000
    chr.[0x1000] <- 0xFFuy // bank1 タイル0 プレーン0 行0=全ビット1
    chr.[0x1008] <- 0x00uy // プレーン1=0 → color=1
    // バンク 0 のタイル 0 は空のまま

    let bus = PpuBus(chr, Horizontal)
    bus.Write(0x2000us, 0x00uy) // タイルの番号は、拡張属性のときもネームテーブルから

    // 0x41 = パレット 1（上 2 bit）+ バンク 1（下 6 bit）。px=8 は 2 枚目のタイルなので、全部のタイルに置く
    let ex = Array.create<byte> 1024 0x41uy
    bus.SetExGraphics(true, ex)

    // 拡張属性がパレット 1 を選べば $16、ふつうの属性（パレット 0）なら $20 になる
    bus.Write(0x3F05us, 0x16uy)
    bus.Write(0x3F01us, 0x20uy)

    let state =
        { PpuState.create () with
            Mask = 0x08uy // 背景だけ出す
            Scanline = 0
            V = 0x0000us }

    let state' = PpuBackground.renderScanline state bus
    state'.FrameBuffer.[8] |> should equal Palette.nesColors.[0x16]

let private exBus (rnd: System.Random) (chrSize: int) (sources: int[] option) =
    let chr = Array.zeroCreate<byte> chrSize
    rnd.NextBytes chr
    let ex = Array.zeroCreate<byte> 1024
    rnd.NextBytes ex
    let bus = PpuBus(chr, Vertical)

    for a in 0x2000..0x27FF do
        bus.Write(uint16 a, byte (rnd.Next 256))

    bus.SetFill(byte (rnd.Next 256), byte (rnd.Next 256))
    sources |> Option.iter bus.SetNtSources
    bus.SetExGraphics(true, ex)
    bus

let private exSources =
    [ None, true
      Some [| -1; -2; -2; -1 |], true
      Some [| 0; -1; -2; 0 |], true
      Some [| -3; -1; -1; -2 |], false
      Some [| -1; -4; -2; -4 |], false ]

[<Fact>]
let ``拡張グラフィックのまとめ取りは、CHR の大きさが 2 のべき乗で、表が面に収まるときだけ使う`` () =
    let rnd = System.Random 20261230

    for size, wide in [ 0x400, true; 0x2000, true; 0x6000, false; 0x40000, true; 0x100000, true ] do
        for sources, inBanks in exSources do
            let bus = exBus rnd size sources
            bus.FastExFetch |> should equal (wide && inBanks)
            bus.SetExGraphics(false, Array.empty)
            bus.FastExFetch |> should equal false

[<Fact>]
let ``拡張グラフィックの背景は、どこから何枚取っても、1 枚ずつ読んだ値と同じ`` () =
    let rnd = System.Random 23632

    for size in [ 0x400; 0x2000; 0x6000; 0x40000; 0x100000 ] do
        for sources, _ in exSources do
            let bus = exBus rnd size sources

            for _ in 1..200 do
                let v0 = uint16 (rnd.Next 0x8000)

                let state =
                    { PpuState.create () with
                        Mask = 0x08uy
                        V = v0
                        T = v0 }

                PpuBackground.startFetch state bus
                let start = state.BgFetchV
                start |> should equal v0
                let upTo = 1 + rnd.Next 33
                PpuBackground.catchUpFetch state bus (rnd.Next upTo) |> ignore
                PpuBackground.catchUpFetch state bus upTo |> ignore

                let mutable v = start

                for tile in 0 .. upTo - 1 do
                    let name = bus.Read(PpuBackground.nametableAddr v)
                    let look = bus.ExRamAttr v
                    let row = int (v >>> 12) &&& 7
                    let lo = int (bus.ExAttrPattern(look, name, row, 0))
                    let hi = int (bus.ExAttrPattern(look, name, row, 1))

                    for x in 0..7 do
                        let bit = 7 - x
                        let want = ((lo >>> bit) &&& 1) ||| (((hi >>> bit) &&& 1) <<< 1)

                        if
                            int state.BgSrcColorBit.[tile * 8 + x] <> want
                            || state.BgSrcPal.[tile * 8 + x] <> (look >>> 6)
                        then
                            failwithf "size=%X sources=%A v=%04X upTo=%d tile=%d x=%d" size sources start upTo tile x

                    v <- PpuBackground.incrementCoarseX v

                state.BgFetchV |> should equal v

[<Fact>]
let ``renderScanline ext-attr off（既定）: bgPatternBase のバンクとふつうの属性で描く`` () =
    let chr = Array.zeroCreate<byte> 0x40000
    chr.[0x0000] <- 0xFFuy // バンク 0 のタイル 0 は色 1
    chr.[0x0008] <- 0x00uy
    chr.[0x1000] <- 0xFFuy // バンク 1 は使われない
    chr.[0x1008] <- 0x00uy

    let bus = PpuBus(chr, Horizontal)
    bus.Write(0x2000us, 0x00uy)
    bus.Write(0x3F01us, 0x20uy) // パレット 0 の色 1

    let state =
        { PpuState.create () with
            Mask = 0x08uy
            Scanline = 0
            V = 0x0000us }

    let state' = PpuBackground.renderScanline state bus
    state'.FrameBuffer.[8] |> should equal Palette.nesColors.[0x20]

// 色の番地は $3F00 + pal*4 + colorBit。パレット 4 つと色 3 つの 12 通りを全部見る
[<Fact>]
let ``renderScanline は pal 0-3 × colorBit 1-3 の全 fan-out を正しい色で描く`` () =
    let chr = Array.zeroCreate<byte> 0x2000
    // タイル 0 の 1 行目は、px0〜3 が色 0・1・2・3、px4〜7 が色 0
    chr.[0] <- 0x50uy
    chr.[8] <- 0x30uy
    let bus = PpuBus(chr, Horizontal)

    // 0〜7 列目は全部タイル 0
    for i in 0..7 do
        bus.Write(0x2000us + uint16 i, 0x00uy)

    // 属性: 列 0-1=pal0 / 2-3=pal1（$23C0=0x04）、4-5=pal2 / 6-7=pal3（$23C1=0x0E）
    bus.Write(0x23C0us, 0x04uy)
    bus.Write(0x23C1us, 0x0Euy)

    // 12 色とも違う番号にする
    bus.Write(0x3F00us, 0x0Fuy) // 背景色
    bus.Write(0x3F01us, 0x01uy) // pal0 色1
    bus.Write(0x3F02us, 0x02uy) // pal0 色2
    bus.Write(0x3F03us, 0x03uy) // pal0 色3
    bus.Write(0x3F05us, 0x05uy) // pal1 色1
    bus.Write(0x3F06us, 0x06uy) // pal1 色2
    bus.Write(0x3F07us, 0x07uy) // pal1 色3
    bus.Write(0x3F09us, 0x09uy) // pal2 色1
    bus.Write(0x3F0Aus, 0x0Auy) // pal2 色2
    bus.Write(0x3F0Bus, 0x0Buy) // pal2 色3
    bus.Write(0x3F0Dus, 0x21uy) // pal3 色1
    bus.Write(0x3F0Eus, 0x22uy) // pal3 色2
    bus.Write(0x3F0Fus, 0x23uy) // pal3 色3

    let state =
        { PpuState.create () with
            Mask = 0x0Auy // 背景を出し、左端も隠さない
            Scanline = 0
            V = 0x0000us
            X = 0uy }

    let s' = PpuBackground.renderScanline state bus
    let fb = s'.FrameBuffer

    // pal0（列 0）
    fb.[1] |> should equal Palette.nesColors.[0x01]
    fb.[2] |> should equal Palette.nesColors.[0x02]
    fb.[3] |> should equal Palette.nesColors.[0x03]
    // pal1（列 2）
    fb.[17] |> should equal Palette.nesColors.[0x05]
    fb.[18] |> should equal Palette.nesColors.[0x06]
    fb.[19] |> should equal Palette.nesColors.[0x07]
    // pal2（列 4）
    fb.[33] |> should equal Palette.nesColors.[0x09]
    fb.[34] |> should equal Palette.nesColors.[0x0A]
    fb.[35] |> should equal Palette.nesColors.[0x0B]
    // pal3（列 6）
    fb.[49] |> should equal Palette.nesColors.[0x21]
    fb.[50] |> should equal Palette.nesColors.[0x22]
    fb.[51] |> should equal Palette.nesColors.[0x23]
    // 色 0 は背景色
    fb.[0] |> should equal Palette.nesColors.[0x0F]
    // スプライト 0 の当たりに使う色番号
    s'.BgLine.[0] |> should equal 0uy
    s'.BgLine.[1] |> should equal 1uy
    s'.BgLine.[2] |> should equal 2uy
    s'.BgLine.[3] |> should equal 3uy

// 画素のループは境界を調べずに配列を引く（FastArray.itemUnchecked）。範囲の外は、.NET では例外だが、
// Fable の JS では undefined が返って静かに違う絵になる。なので、添字が範囲に収まることのほうを見る

[<Fact>]
let ``BG 中間バッファは px 255 + fineX 7 の添字に届く`` () =
    // 添字は px + fineX で、最大 255 + 7 = 262
    let s = PpuState.create ()
    s.BgSrcColorBit.Length |> should be (greaterThanOrEqualTo 263)
    s.BgSrcPal.Length |> should be (greaterThanOrEqualTo 263)

[<Fact>]
let ``BgPalBuf は pal 3 colorBit 3 の添字に届く`` () =
    // 添字は pal * 4 + colorBit で、最大 15
    let s = PpuState.create ()
    s.BgPalBuf.Length |> should be (greaterThanOrEqualTo 16)

[<Fact>]
let ``$2005 は何を書いても fine X を 3bit に落とす`` () =
    // fineX に外から値が入るのは、ここと SaveState の復元だけ
    for v in 0..255 do
        let s = PpuRegisters.writeScroll (PpuState.create ()) (byte v)
        s.X |> should be (lessThanOrEqualTo 7uy)

[<Fact>]
let ``1 行ぶんまとめて取る近道は、1 枚ずつ Read する道と同じ BG を作る`` () =
    let rng = System.Random(20261211)
    let mirrors = [| Horizontal; Vertical; SingleScreenLower; SingleScreenUpper |]
    let mutable fastRuns = 0

    for chrLen in [| 0x2000; 0x40000; 0x3000 |] do
        for trial in 0..199 do
            let chr = Array.init chrLen (fun _ -> byte (rng.Next 256))
            let mirror = mirrors.[rng.Next 4]
            let banks = Array.init 8 (fun _ -> rng.Next(chrLen / 0x400) * 0x400)
            let vram = Array.init 0x1000 (fun _ -> byte (rng.Next 256))
            let pal = Array.init 32 (fun _ -> byte (rng.Next 64))
            let protect = trial % 17 = 0
            let ctrl = byte (rng.Next 256)
            let v = uint16 (rng.Next 0x8000)
            let x = byte (rng.Next 8)
            let mask = byte (rng.Next 256) ||| 0x08uy
            let split = rng.Next 34
            let scanline = rng.Next 240

            let run (fast: bool) =
                let bus = PpuBus(chr, mirror)
                bus.SetChrBanks banks
                bus.ChrProtected <- protect

                for i in 0 .. vram.Length - 1 do
                    bus.Write(0x2000us + uint16 i, vram.[i])

                for i in 0..31 do
                    bus.Write(0x3F00us + uint16 i, pal.[i])

                if not fast then
                    bus.OnAddress <- ignore

                bus.FastBgFetch |> should equal fast

                if fast then
                    fastRuns <- fastRuns + 1

                let s =
                    { PpuState.create () with
                        Ctrl = ctrl
                        Mask = mask
                        Scanline = scanline
                        V = v
                        T = v
                        X = x }

                let s = PpuBackground.catchUpFetch s bus split
                let s = PpuBackground.renderScanline s bus
                let line = s.Scanline * 256

                (s.V,
                 Array.copy s.BgSrcColorBit,
                 Array.copy s.BgSrcPal,
                 Array.copy s.BgLine,
                 Array.sub s.FrameBuffer line 256)

            run false |> should equal (run true)

    fastRuns |> should equal 600

[<Fact>]
let ``近道は A12 を伏せているか誰も読みを聞いていなくて、NT が面に写せて、拡張属性も無いときだけ使う`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.FastBgFetch |> should equal true
    bus.OnChrFetched <- ignore
    bus.FastBgFetch |> should equal false
    bus.SuppressA12 <- true
    bus.FastBgFetch |> should equal true

    for sources, fast in
        [ [| -1; -1; -2; -2 |], true
          [| 0x400; -1; 0x1C00; -2 |], true
          [| 0x401; -1; -1; -1 |], false
          [| 0x2000; -1; -1; -1 |], false
          [| -1; -3; -1; -1 |], false
          [| -1; -1; -1; -4 |], false ] do
        bus.SetNtSources sources
        bus.FastBgFetch |> should equal fast

    bus.ClearNtSources()

    let watched = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    watched.OnNametableFetch <- ignore
    watched.FastBgFetch |> should equal true
    watched.SetNtSources [| -1; -1; -2; -2 |]
    watched.FastBgFetch |> should equal false
    bus.SetExGraphics(true, Array.zeroCreate 1024)
    bus.FastBgFetch |> should equal false
    bus.SetExGraphics(false, Array.empty)
    bus.FastBgFetch |> should equal true

[<Fact>]
let ``誰も読みを聞いていなくても、背景の模様を別のバンクから読むあいだは近道を使わない`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SplitBgChr(true, false)
    bus.FastBgFetch |> should equal false
    bus.SplitBgChr(false, false)
    bus.FastBgFetch |> should equal true

[<Fact>]
let ``renderScanline は 8 画素の中で透明と色が混ざっても、どのパレットでも透明を背景色で描く`` () =
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0] <- 0x51uy
    chr.[8] <- 0x31uy
    let colorBits = [| 0; 1; 2; 3; 0; 0; 0; 3 |]
    let bus = PpuBus(chr, Horizontal)

    for i in 0..31 do
        bus.Write(0x2000us + uint16 i, 0x00uy)

    bus.Write(0x23C0us, 0x04uy)
    bus.Write(0x23C1us, 0x0Euy)

    for i in 0..15 do
        bus.Write(0x3F00us + uint16 i, byte (0x10 + i))

    let palOf (tile: int) =
        match (tile % 32) / 2 with
        | 1 -> 1
        | 2 -> 2
        | 3 -> 3
        | _ -> 0

    for fineX in [ 0; 3 ] do
        let state =
            { PpuState.create () with
                Mask = 0x0Auy
                Scanline = 0
                V = 0x0000us
                X = byte fineX }

        let fb = (PpuBackground.renderScanline state bus).FrameBuffer

        let expected =
            [| for px in 0..255 do
                   let s = px + fineX
                   let cb = colorBits.[s % 8]
                   let idx = if cb = 0 then 0 else palOf (s / 8) * 4 + cb
                   Palette.nesColors.[0x10 + idx] |]

        Assert.Equal<uint32[]>(expected, Array.sub fb 0 256)

[<Fact>]
let ``renderScanline は、取り込んだ色番号とパレット番号を 1 画素ずつ引いた色で描く`` () =
    let rng = System.Random(20261213)

    for trial in 0..999 do
        let chr = Array.init 0x2000 (fun _ -> byte (rng.Next 256))
        let bus = PpuBus(chr, Horizontal)
        bus.Palette <- Array.init 64 (fun _ -> uint32 (rng.NextInt64 0x100000000L))

        for i in 0..0x7FF do
            let tile = if trial % 3 = 0 then rng.Next 2 else rng.Next 256
            bus.Write(0x2000us + uint16 (i &&& 0x3FF) + (if i > 0x3FF then 0x800us else 0us), byte tile)

        for i in 0..31 do
            bus.Write(0x3F00us + uint16 i, byte (rng.Next 64))

        let v = uint16 (rng.Next 0x8000)
        let clip = trial / 8 % 2 = 0

        let state =
            { PpuState.create () with
                Ctrl = byte (rng.Next 256)
                Mask = (if clip then 0x08uy else 0x0Auy)
                Scanline = rng.Next 240
                V = v
                T = v
                X = byte (trial % 8) }

        let guard = 0x12345678u
        Array.fill state.FrameBuffer 0 state.FrameBuffer.Length guard
        let s = PpuBackground.renderScanline state bus
        let line = state.Scanline * 256

        for px in 0..255 do
            let i = px + trial % 8
            let c = int s.BgSrcColorBit.[i]

            let idx =
                if c = 0 || (clip && px < 8) then
                    0
                else
                    int s.BgSrcPal.[i] * 4 + c

            let expected = bus.Palette.[int (bus.Read(0x3F00us + uint16 idx)) &&& 0x3F]

            if s.FrameBuffer.[line + px] <> expected then
                failwithf "trial=%d px=%d: expected %08X, actual %08X" trial px expected s.FrameBuffer.[line + px]

        for i in 0 .. s.FrameBuffer.Length - 1 do
            if (i < line || i >= line + 256) && s.FrameBuffer.[i] <> guard then
                failwithf "trial=%d: ほかの行の %d 番まで書いた" trial i

        let colorBits = Array.sub s.BgSrcColorBit (trial % 8) 256
        Assert.Equal<byte[]>(colorBits, s.BgLine)

        // 239 行目は、画素を飛ばしていても色番号を残す行
        bus.SkipPixels <- true

        let skipped =
            PpuBackground.renderScanline
                { PpuState.create () with
                    Ctrl = state.Ctrl
                    Mask = state.Mask
                    Scanline = 239
                    V = v
                    T = v
                    X = state.X }
                bus

        Assert.Equal<byte[]>(colorBits, skipped.BgLine)

// SuppressA12 を下ろすと 1 枚ずつ Read する道になる。同じ bus の今の中身から、答えの行を作れる
let private renderLineAt (x: byte) (bus: PpuBus) (fast: bool) (ctrl: byte) (v: uint16) =
    bus.SuppressA12 <- fast

    let state () =
        { PpuState.create () with
            Ctrl = ctrl
            Mask = 0x0Auy
            Scanline = 10
            V = v
            T = v
            X = x }

    let drawn = PpuBackground.renderScanline (state ()) bus
    let fetched = PpuBackground.catchUpFetch (state ()) bus 33

    struct (drawn.V,
            Array.sub drawn.FrameBuffer (10 * 256) 256,
            Array.copy drawn.BgLine,
            Array.sub fetched.BgSrcColorBit 0 264,
            Array.sub fetched.BgSrcPal 0 264)

let private renderLine = renderLineAt 0uy

// CHR-RAM 16 KB に乱数、NT にも乱数
let private randomBus () =
    let rng = System.Random(20261217)
    let bus = PpuBus(Array.empty, Vertical, 0x4000)
    bus.LoadChr(Array.init 0x4000 (fun _ -> byte (rng.Next 256)))
    bus.LoadVram(Array.init 2048 (fun _ -> byte (rng.Next 256)))
    bus.SetChrBanks(Array.init 8 (fun i -> i * 0x400))

    // パレットの違いが画素に出るように、32 色とも別の番号にする
    for i in 0..31 do
        bus.Write(0x3F00us + uint16 i, byte i)

    bus

let private lineChanges: (string * (PpuBus -> unit)) list =
    let bank (slot: int) (bus: PpuBus) =
        bus.SetChrBanks(Array.init 8 (fun i -> if i = slot then 0x2000 + i * 0x400 else i * 0x400))

    [ "名前の書き込み", (fun bus -> bus.Write(0x2000us, bus.Peek 0x2000us ^^^ 0x55uy))
      "属性の書き込み", (fun bus -> bus.Write(0x23C0us, bus.Peek 0x23C0us ^^^ 0x03uy))
      "となりの画面の書き込み", (fun bus -> bus.Write(0x2400us, bus.Peek 0x2400us ^^^ 0x55uy))
      "バンク指定の書き込み",
      (fun bus ->
          bus.SetNtSources [| -1; -2; -1; -2 |]
          bus.Write(0x2000us, bus.Peek 0x2000us ^^^ 0x55uy)
          bus.ClearNtSources())
      "ミラー", (fun bus -> bus.SetMirror SingleScreenUpper)
      "VRAM の読み込み", (fun bus -> bus.LoadVram(Array.create 2048 0x5Auy))
      "CHR-RAM の書き込み",
      (fun bus ->
          let a = uint16 (bus.Peek 0x2000us) <<< 4
          bus.Write(a, bus.Peek a ^^^ 0xFFuy))
      "CHR-RAM の読み込み", (fun bus -> bus.LoadChr(Array.create 0x4000 0x3Cuy))
      "CHR の保護", (fun bus -> bus.ChrProtected <- true)
      "バンク 0", bank 0
      "バンク 1", bank 1
      "バンク 2", bank 2
      "バンク 3", bank 3 ]

[<Fact>]
let ``同じ行をもう一度描くとき、あいだに変わったものを見落とさない`` () =
    for name, change in lineChanges do
        let bus = randomBus ()
        let before = renderLine bus true 0uy 0us
        renderLine bus true 0uy 0us |> should equal before

        change bus
        let after = renderLine bus true 0uy 0us
        (name, after) |> should equal (name, renderLine bus false 0uy 0us)
        // 変わらない変更では、見落としても緑になる
        (name, after) |> should not' (equal (name, before))

[<Fact>]
let ``同じ行をもう一度描くとき、スクロールとパターンの表の違いを見分ける`` () =
    let bus = randomBus ()
    renderLine bus true 0uy 0us |> ignore

    for ctrl, v in
        [ 0uy, 1us
          0uy, 0x400us
          0uy, 0x800us
          0uy, 0x1000us
          0x10uy, 0us
          0uy, 0x1Fus
          0uy, 0us ] do
        let expected = renderLine bus false ctrl v
        renderLine bus true ctrl v |> should equal expected
        renderLine bus true ctrl v |> should equal expected

[<Fact>]
let ``読んだ行を記録しているあいだは、2 回目に描いた行も読んだとおりに残る`` () =
    let bus = randomBus ()
    let struct (_, _, _, colorBit, pal) = renderLine bus true 0uy 0us
    bus.CaptureLines <- true
    renderLine bus true 0uy 0us |> ignore

    Assert.Equal<byte[]>(colorBit, Array.init 264 (fun i -> bus.FetchedColorBit(10, i)))
    Assert.Equal<byte[]>(pal, Array.init 264 (fun i -> bus.FetchedPal(10, i)))

[<Fact>]
let ``書き込みとバンクの切り替えを混ぜて同じ行を何度描いても、1 枚ずつ読んだ行と同じ`` () =
    let rng = System.Random(3003)
    let bus = randomBus ()
    // NT の $2000-$2FFF と CHR の両方に、同じ値の書き込みも混ぜる
    for _ in 1..4000 do
        match rng.Next 12 with
        | 0 -> bus.Write(uint16 (0x2000 + rng.Next 0x1000), byte (rng.Next 256))
        | 1 ->
            let a = uint16 (rng.Next 0x3000)
            bus.Write(a, bus.Peek a)
        | 2 -> bus.Write(uint16 (rng.Next 0x2000), byte (rng.Next 256))
        | 3 -> bus.SetChrBanks(Array.init 8 (fun _ -> rng.Next 16 * 0x400))
        | 4 -> bus.SetMirror(if rng.Next 2 = 0 then Vertical else Horizontal)
        | 5 -> bus.ChrProtected <- rng.Next 4 = 0
        | _ -> ()

        let ctrl = byte (rng.Next 2 * 0x10)
        let v = uint16 (rng.Next 3 ||| (rng.Next 2 <<< 10) ||| (rng.Next 2 <<< 12))
        let x = byte (rng.Next 8)
        renderLineAt x bus true ctrl v |> should equal (renderLineAt x bus false ctrl v)

[<Fact>]
let ``NT の置き場所を何度替えても、1 枚ずつ読んだ行と同じで、写した ROM の面に書いても変わらない`` () =
    let rng = System.Random(3005)
    let chr = Array.init 0x4000 (fun _ -> byte (rng.Next 256))
    let vram = Array.init 2048 (fun _ -> byte (rng.Next 256))
    let mutable shared = 0

    let ready () =
        let bus = PpuBus(Array.copy chr, Horizontal)
        bus.LoadVram vram

        for i in 0..31 do
            bus.Write(0x3F00us + uint16 i, byte i)

        bus

    let kept, slow = ready (), ready ()
    slow.OnAddress <- ignore
    slow.OnNametableFetch <- ignore

    for n in 1..6000 do
        let change: PpuBus -> unit =
            match rng.Next 12 with
            | 0
            | 1 ->
                let sources =
                    Array.init 4 (fun _ ->
                        if rng.Next 2 = 0 then
                            -1 - rng.Next 2
                        else
                            rng.Next 16 * 0x400)

                fun bus -> bus.SetNtSources sources
            | 2 -> fun bus -> bus.ClearNtSources()
            | 3 ->
                let m = [ Horizontal; Vertical; SingleScreenLower; SingleScreenUpper ].[rng.Next 4]

                fun bus -> bus.SetMirror m
            | 4 ->
                let banks = Array.init 8 (fun _ -> rng.Next 16 * 0x400)
                fun bus -> bus.SetChrBanks banks
            | 5
            | 6
            | 7 ->
                let a, value = uint16 (0x2000 + rng.Next 0x1000), byte (rng.Next 256)
                fun bus -> bus.Write(a, value)
            | _ -> ignore

        change kept
        change slow

        let ctrl = byte (rng.Next 2 * 0x10)
        let v = uint16 (rng.Next 3 ||| (rng.Next 4 <<< 10) ||| (rng.Next 2 <<< 12))
        let x = byte (rng.Next 8)

        if kept.FastBgFetch then
            shared <- shared + 1

        slow.SuppressA12 <- false
        let expected = renderLineAt x slow false ctrl v
        (n, renderLineAt x kept true ctrl v) |> should equal (n, expected)

    shared |> should equal 6000
    kept.SnapshotVram() |> should equal (slow.SnapshotVram())
    kept.SnapshotVram().Length |> should equal 2048

[<Fact>]
let ``NT の差し替えをやめると、あいだに変えたミラーの並びに戻る`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Vertical)
    bus.Write(0x2000us, 0x11uy)
    bus.Write(0x2400us, 0x22uy)

    let seen () =
        [ for slot in 0..3 -> bus.Peek(0x2000us + uint16 (slot * 0x400)) ]

    bus.SetNtSources [| -2; -2; -2; -1 |]
    seen () |> should equal [ 0x22uy; 0x22uy; 0x22uy; 0x11uy ]
    bus.ClearNtSources()
    seen () |> should equal [ 0x11uy; 0x22uy; 0x11uy; 0x22uy ]

    bus.SetNtSources [| -2; -2; -2; -1 |]
    bus.SetMirror Horizontal
    seen () |> should equal [ 0x22uy; 0x22uy; 0x22uy; 0x11uy ]
    bus.ClearNtSources()
    seen () |> should equal [ 0x11uy; 0x11uy; 0x22uy; 0x22uy ]

[<Fact>]
let ``NT に見せたカートリッジの CHR-RAM への書き込みも、パターンとして描き直す`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Vertical, 0, 0x2000)
    bus.SetChrBanks(Array.init 8 (fun i -> 0x2000 + i * 0x400))
    let before = renderLine bus true 0uy 0us

    bus.SetNtSources [| 0x2000; 0x2000; 0x2000; 0x2000 |]
    bus.Write(0x2000us, 0xFFuy)
    bus.ClearNtSources()

    let after = renderLine bus true 0uy 0us
    after |> should equal (renderLine bus false 0uy 0us)
    after |> should not' (equal before)

[<Fact>]
let ``拡張グラフィックの行を使い回しても、毎回取り直した画と同じ`` () =
    let rnd = System.Random 335
    let looks = Array.init 2 (fun _ -> Array.zeroCreate<byte> 1024)

    // 控えを使う側と、1 行ごとに取り直す側（CaptureLines のあいだは控えを使わない）
    let buses =
        Array.init 2 (fun i ->
            let bus = PpuBus(Array.empty, Vertical, 0x2000)
            bus.CaptureLines <- (i = 1)
            bus)

    let states = Array.init 2 (fun _ -> PpuState.create ())

    let write (address: int) (value: byte) =
        for bus in buses do
            bus.Write(uint16 address, value)

    let look (at: int) (value: byte) =
        for ex in looks do
            ex.[at] <- value

    let graphics (on: bool) =
        for i in 0..1 do
            buses.[i].SetExGraphics(on, (if on then looks.[i] else Array.empty))

    for at in 0..0x27FF do
        write at (byte (rnd.Next 256))

    for at in 0..0x3FF do
        look at (byte (rnd.Next 256))

    for at in 0..31 do
        write (0x3F00 + at) (byte (rnd.Next 64))

    let mutable v = 0us
    let mutable fineX = 0uy
    let mutable mask = 0x0Auy

    for frame in 0..79 do
        match rnd.Next 10 with
        | 0 -> write (0x3F00 + rnd.Next 32) (byte (rnd.Next 64))
        | 1 -> v <- uint16 (rnd.Next 0x7000)
        | 2 -> v <- v ^^^ uint16 (1 + rnd.Next 31)
        | 3 -> v <- v ^^^ 0x0400us
        | 4 -> fineX <- byte (rnd.Next 8)
        | 5 -> mask <- mask ^^^ 0x02uy
        | _ -> ()

        // 同じ絵が並ぶ行。横に動いても読んだ値は同じなので、位置も見ないと見落とす
        if rnd.Next 3 = 0 then
            let row = rnd.Next 32
            let name = byte (rnd.Next 256)
            let ex = byte (rnd.Next 256)

            for at in 0..31 do
                write (0x2000 + row * 32 + at) name
                write (0x2400 + row * 32 + at) name
                look (row * 32 + at) ex

        for line in 0..239 do
            match rnd.Next 60 with
            | 0 -> write (0x2000 + rnd.Next 0x800) (byte (rnd.Next 256))
            | 1 -> look (rnd.Next 0x400) (byte (rnd.Next 256))
            | 2 when frame % 8 = 0 -> write (rnd.Next 0x2000) (byte (rnd.Next 256)) // 毎コマ書くと控えが残らない
            | 3 -> graphics (rnd.Next 4 > 0)
            | _ -> ()

            let at =
                uint16 (((int v &&& 0x7FFF) + (line >>> 3) * 32) &&& 0xFFF ||| ((line &&& 7) <<< 12))

            for i in 0..1 do
                let state = states.[i]
                state.Scanline <- line
                state.Mask <- mask
                state.X <- fineX
                state.V <- at
                state.T <- at
                PpuBackground.renderScanline state buses.[i] |> ignore

            for x in line * 256 .. line * 256 + 255 do
                if states.[0].FrameBuffer.[x] <> states.[1].FrameBuffer.[x] then
                    failwithf "frame=%d line=%d x=%d ex=%b" frame line (x &&& 255) buses.[0].ExGraphics

            if states.[0].V <> states.[1].V then
                failwithf "frame=%d line=%d の V" frame line

[<Fact>]
let ``絵を何枚か書き換えながら同じ行を何度描いても、1 枚ずつ読んだ行と同じ`` () =
    let rng = System.Random 337
    // 絵の置き場は 8 面。バンクで重ねると、同じ絵が 2 つの番号で見える
    let buses = Array.init 2 (fun _ -> PpuBus(Array.empty, Vertical, 0x2000))
    let slow = buses.[1]
    slow.OnAddress <- ignore
    slow.OnNametableFetch <- ignore

    let write (a: int) (value: byte) =
        for bus in buses do
            bus.Write(uint16 a, value)

    // 行に並ぶ絵を絞る。どの番号も出る行だと、書き換えた絵が載っているかの判定が試せない
    // 1 行おきに、使う面を 2 つに絞る。使っていない面のバンクだけが動く場面を作る
    let name (a: int) =
        byte ((rng.Next(if a &&& 0x20 = 0 then 4 else 2) <<< 6) ||| rng.Next 12)

    for a in 0..0x1FFF do
        write a (byte (rng.Next 256))

    for a in 0x2000..0x2FFF do
        write a (if a &&& 0x3FF >= 0x3C0 then byte (rng.Next 256) else name a)

    for i in 0..31 do
        write (0x3F00 + i) (byte i)

    let mutable lastTile = 0
    let mutable shown = 0
    let mutable ctrl = 0uy
    let mutable v = 0us

    for n in 1..20000 do
        match rng.Next 40 with
        | 0 ->
            // たまに 1 KB の区切りからずらす
            let off = if rng.Next 4 = 0 then 0x200 else 0

            let banks =
                Array.init 8 (fun i -> (if rng.Next 3 = 0 then rng.Next 8 else i) * 0x400 + off)

            for bus in buses do
                bus.SetChrBanks banks
        | 1 ->
            let m = [ Horizontal; Vertical; SingleScreenLower; SingleScreenUpper ].[rng.Next 4]

            for bus in buses do
                bus.SetMirror m
        | 2 ->
            let chr = Array.init 0x2000 (fun _ -> byte (rng.Next 256))

            for bus in buses do
                bus.LoadChr chr
        | 3
        | 4
        | 5 ->
            let a = 0x2000 + rng.Next 0x1000 &&& ~~~0x3E0 ||| (rng.Next 2 <<< 5)
            write a (name a)
        | 6 ->
            let sources = Array.init 4 (fun _ -> -1 - rng.Next 2)

            for bus in buses do
                bus.SetNtSources sources
        | 7 ->
            for bus in buses do
                bus.ClearNtSources()
        | _ -> ()

        // 1 回に変える絵の数は、覚えておける 8 枚の前後まで
        for _ in 1 .. (if rng.Next 4 = 0 then rng.Next 12 else rng.Next 3) do
            if rng.Next 3 > 0 then
                lastTile <- (rng.Next 8 <<< 6) ||| rng.Next 14

            write (lastTile * 16 + rng.Next 2 * 8 + rng.Next 2) (byte (rng.Next 256))

        // 続けて同じ行を描く。毎回ちがう行だと、覚えた 8 枚があふれてからしか戻らない
        if rng.Next 6 = 0 then
            ctrl <- byte (rng.Next 2 * 0x10)

            v <-
                uint16 (
                    (rng.Next 3 * 9)
                    ||| (rng.Next 2 <<< 5)
                    ||| (rng.Next 4 <<< 10)
                    ||| (rng.Next 2 <<< 12)
                )

        slow.SuppressA12 <- false
        let expected = renderLineAt 0uy slow false ctrl v
        slow.FastBgFetch |> should equal false
        let actual = renderLineAt 0uy buses.[0] true ctrl v

        if actual <> expected then
            failwithf "%d 回目 v=%04X ctrl=%02X" n v ctrl

        if buses.[0].FastBgFetch then
            shown <- shown + 1

    shown |> should equal 20000
