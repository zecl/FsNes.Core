module FsNes.Core.Tests.Unit.Ppu.PaletteSwapTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

/// 64 色とも、番号がそのまま色に出る検査用のパレット。既定のパレットと同じ色は無い
let private mkProbePalette () =
    Array.init 64 (fun i -> 0xFF000000u ||| (uint32 i * 0x00010101u) ||| 0x00808080u)

let private mkSlot x lo hi pal behindBg oamIdx : PpuSprites.SpriteSlot =
    { X = x
      Lo = lo
      Hi = hi
      Palette = pal
      BehindBg = behindBg
      OamIdx = oamIdx }

[<Fact>]
let ``PpuBus の既定パレットは Palette.nesColors そのもの`` () =
    let bus = PpuBus([||], Horizontal)
    // 値だけを比べると、中身が同じ別の配列でも通ってしまう
    System.Object.ReferenceEquals(bus.Palette, Palette.nesColors)
    |> should equal true

[<Fact>]
let ``BG 無効時の背景色は差し替えたパレットから引く`` () =
    let bus = PpuBus([||], Horizontal)
    let probe = mkProbePalette ()
    bus.Palette <- probe
    bus.Write(0x3F00us, 0x0Fuy)

    let state =
        { PpuState.create () with
            Mask = 0x00uy
            Scanline = 0 }

    let state' = PpuBackground.renderScanline state bus

    state'.FrameBuffer.[0] |> should equal probe.[0x0F]
    state'.FrameBuffer.[255] |> should equal probe.[0x0F]
    state'.FrameBuffer.[0] |> should not' (equal Palette.nesColors.[0x0F])

[<Fact>]
let ``BG のパレットスナップショットは差し替えたパレットから引く`` () =
    // PpuBackground.beginFetchIfNeeded が作る BgPalBuf（$3F00-$3F1F の 32 色）
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0] <- 0xFFuy // タイル 0 プレーン 0 行 0 = 全ビット 1 → 色インデックス 1
    let bus = PpuBus(chr, Horizontal)
    let probe = mkProbePalette ()
    bus.Palette <- probe
    bus.Write(0x3F01us, 0x16uy) // BG パレット 0 の色 1

    let state =
        { PpuState.create () with
            Mask = 0x08uy // BG 有効
            Scanline = 0 }

    let state' = PpuBackground.renderScanline state bus

    state'.BgPalBuf.[1] |> should equal probe.[0x16]
    // 左端 8 画素は隠れて背景色になるので、px=8 を見る
    state'.FrameBuffer.[8] |> should equal probe.[0x16]
    state'.FrameBuffer.[8] |> should not' (equal Palette.nesColors.[0x16])

[<Fact>]
let ``BgPalBuf の後半 16 色も $3F10 系の鏡を含めて引く`` () =
    let bus = PpuBus(Array.zeroCreate<byte> 0x2000, Horizontal)
    let probe = mkProbePalette ()
    bus.Palette <- probe
    bus.Write(0x3F00us, 0x0Fuy)
    bus.Write(0x3F11us, 0x21uy)
    bus.Write(0x3F14us, 0x2Auy)
    bus.Write(0x3F08us, 0x16uy)
    bus.Write(0x3F1Cus, 0x30uy)

    let state =
        { PpuState.create () with
            Mask = 0x08uy
            Scanline = 0 }

    let state' = PpuBackground.renderScanline state bus

    state'.BgPalBuf.[0x11] |> should equal probe.[0x21]
    state'.BgPalBuf.[0x10] |> should equal probe.[0x0F]
    state'.BgPalBuf.[0x14] |> should equal probe.[0x2A]
    state'.BgPalBuf.[0x04] |> should equal probe.[0x2A]
    state'.BgPalBuf.[0x18] |> should equal probe.[0x16]
    state'.BgPalBuf.[0x1C] |> should equal probe.[0x30]
    state'.BgPalBuf.[0x0C] |> should equal probe.[0x30]

[<Fact>]
let ``スプライトの色は差し替えたパレットから引く`` () =
    let bus = PpuBus([||], Horizontal)
    let probe = mkProbePalette ()
    bus.Palette <- probe
    bus.Write(0x3F11us, 0x10uy) // スプライトパレット 0 の色 1

    let state =
        { PpuState.create () with
            Mask = 0x10uy } // スプライト有効

    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 1 |]
    let state' = PpuSprites.renderSprites state bus 0 slots

    state'.FrameBuffer.[10] |> should equal probe.[0x10]
    state'.FrameBuffer.[10] |> should not' (equal Palette.nesColors.[0x10])

[<Fact>]
let ``スプライトのパレット番号が 4 以上でも $3F00 からの 32 バイトに折り返す`` () =
    let bus = PpuBus([||], Horizontal)
    let probe = mkProbePalette ()
    bus.Palette <- probe
    bus.Write(0x3F01us, 0x21uy)

    let state =
        { PpuState.create () with
            Mask = 0x10uy }

    let slots = [| mkSlot 10 0x80uy 0x00uy 4uy false 1 |]
    let state' = PpuSprites.renderSprites state bus 0 slots

    state'.FrameBuffer.[10] |> should equal probe.[0x21]

[<Fact>]
let ``パレットの差し替えは PpuBus インスタンスごとに独立している`` () =
    let busA = PpuBus([||], Horizontal)
    let busB = PpuBus([||], Horizontal)
    let probe = mkProbePalette ()

    busA.Palette <- probe

    System.Object.ReferenceEquals(busA.Palette, probe) |> should equal true

    System.Object.ReferenceEquals(busB.Palette, Palette.nesColors)
    |> should equal true

    // 既定のパレットの中身は書き換わっていない
    Palette.nesColors.[0x0F] |> should not' (equal probe.[0x0F])

[<Theory>]
[<InlineData(0)>]
[<InlineData(32)>]
[<InlineData(63)>]
[<InlineData(65)>]
let ``64 色でないパレットは弾く`` (len: int) =
    let bus = PpuBus([||], Horizontal)

    (fun () -> bus.Palette <- Array.zeroCreate<uint32> len)
    |> should throw typeof<System.ArgumentException>

    // 弾いたあとも既定のまま
    System.Object.ReferenceEquals(bus.Palette, Palette.nesColors)
    |> should equal true

// ブラウザの canvas（Fable で焼いた JS）は R と B の並びが逆なので、色をパレットの段階で入れ替える
// R と B が同じ色は、入れ替えなくても通ってしまうので使わない

[<Fact>]
let ``toAbgr は R と B を入れ替える`` () =
    // nesColors.[1] = 0xFF001C95（R=00 G=1C B=95）→ ABGR は 0xFF951C00
    Palette.toAbgr Palette.nesColors.[1] |> should equal 0xFF951C00u

    Palette.toAbgr Palette.nesColors.[1]
    |> should not' (equal Palette.nesColors.[1])

[<Fact>]
let ``toAbgr は緑を動かさない`` () =
    // 真ん中のバイトは動かない
    Palette.toAbgr 0x0000FF00u |> should equal 0xFF00FF00u

[<Fact>]
let ``toAbgr は α を 0xFF に固定する`` () =
    // canvas は α が 0 だと透ける
    Palette.toAbgr 0x00112233u |> should equal 0xFF332211u

[<Fact>]
let ``toAbgr を 2 回かけると元に戻る`` () =
    for c in Palette.nesColors do
        Palette.toAbgr (Palette.toAbgr c) |> should equal c

[<Fact>]
let ``nesColors は 64 色とも α が 0xFF`` () =
    // 既定の表は toAbgr を通さずに使う道がある。α が 0 の色が混じると、.NET では害が無くても、canvas では透ける
    Palette.nesColors.Length |> should equal 64

    for c in Palette.nesColors do
        c &&& 0xFF000000u |> should equal 0xFF000000u

[<Fact>]
let ``変換したパレットは 64 色のまま PpuBus に入る`` () =
    let bus = PpuBus([||], Horizontal)
    let abgr = Array.map Palette.toAbgr Palette.nesColors
    bus.Palette <- abgr

    bus.Palette.Length |> should equal 64
    System.Object.ReferenceEquals(bus.Palette, abgr) |> should equal true

[<Fact>]
let ``null パレットは弾く`` () =
    let bus = PpuBus([||], Horizontal)

    // F# からは null を渡せないので、C# から渡された形を作る
    (fun () -> bus.Palette <- Unchecked.defaultof<uint32 array>)
    |> should throw typeof<System.ArgumentException>

    System.Object.ReferenceEquals(bus.Palette, Palette.nesColors)
    |> should equal true

// 32 タイルが色 1・2・3 を順に出し、属性で 4 つのパレットを全部使う 1 行
let private stripedBus () : PpuBus =
    let chr = Array.zeroCreate<byte> 0x2000

    for color in 1..3 do
        for row in 0..7 do
            chr.[color * 16 + row] <- (if color &&& 1 <> 0 then 0xFFuy else 0uy)
            chr.[color * 16 + 8 + row] <- (if color &&& 2 <> 0 then 0xFFuy else 0uy)

    let bus = PpuBus(chr, Horizontal)

    for column in 0..31 do
        bus.Write(0x2000us + uint16 column, byte (column % 4))

    for column in 0..7 do
        bus.Write(0x23C0us + uint16 column, (if column % 2 = 0 then 0x04uy else 0x0Euy))

    for i in 0..31 do
        bus.Write(0x3F00us + uint16 i, byte (i + 1))

    bus

let private stripedState () : PpuState =
    { PpuState.create () with
        Mask = 0x0Auy
        Scanline = 0 }

let private checkLine (step: string) (bus: PpuBus) (state: PpuState) =
    state.V <- 0us
    state.T <- 0us
    PpuBackground.renderScanline state bus |> ignore

    for i in 0..31 do
        let expected = bus.Palette.[int (bus.Read(0x3F00us + uint16 i)) &&& 0x3F]

        if state.BgPalBuf.[i] <> expected then
            failwithf "%s: 控えの %d 番は %08X のはずが %08X" step i expected state.BgPalBuf.[i]

    for column in 0..31 do
        let color = column % 4
        let attribute = if column / 4 % 2 = 0 then 0x04 else 0x0E
        let pal = (attribute >>> (column &&& 2)) &&& 3
        let at = if color = 0 then 0 else pal * 4 + color
        let expected = bus.Palette.[int (bus.Read(0x3F00us + uint16 at)) &&& 0x3F]
        let actual = state.FrameBuffer.[state.Scanline * 256 + column * 8]

        if actual <> expected then
            failwithf "%s: %d 列目は %08X のはずが %08X" step column expected actual

[<Fact>]
let ``同じコマの中でパレットの 1 色を替えると、次に描く行から替わる`` () =
    let bus = stripedBus ()
    let state = stripedState ()
    checkLine "はじめ" bus state

    for i in 0..31 do
        bus.Write(0x3F00us + uint16 i, byte (0x3F - i))
        checkLine $"$3F%02X{i} に書いた" bus state
        bus.PaletteRam.[i] <- byte (i ^^^ 0x15)
        checkLine $"PaletteRam.[{i}] を直に書いた" bus state

[<Fact>]
let ``同じコマの中で色の表を差し替えると、次に描く行から替わる`` () =
    let bus = stripedBus ()
    let state = stripedState ()
    checkLine "はじめ" bus state
    bus.Palette <- mkProbePalette ()
    checkLine "差し替えた" bus state
    bus.DrawIndexes true
    checkLine "番号で描く" bus state
    bus.DrawIndexes false
    checkLine "色に戻した" bus state

[<Fact>]
let ``色の表の中身を直に書き換えると、次のコマから替わる`` () =
    let bus = stripedBus ()
    let state = stripedState ()
    let colors = mkProbePalette ()
    bus.Palette <- colors
    checkLine "はじめ" bus state

    for i in 0..63 do
        colors.[i] <- colors.[i] ^^^ 0x00FFFFFFu

    state.FrameCount <- state.FrameCount + 1UL
    checkLine "次のコマ" bus state

[<Fact>]
let ``1 つのバスで 2 つの状態を交互に描いても、セーブを読んだあとでも、色は正しい`` () =
    let bus = stripedBus ()
    let first = stripedState ()
    let second = stripedState ()
    checkLine "1 つ目" bus first
    checkLine "2 つ目" bus second
    checkLine "1 つ目に戻る" bus first
    bus.LoadPalette(Array.init 32 (fun i -> bus.PaletteRam.[i]))
    PpuState.forgetWork first
    checkLine "読んだあと" bus first

[<Fact>]
let ``行の背景を取り込んだあとで別の状態を描いても、残りは取り込んだ時の色で描く`` () =
    let bus = stripedBus ()
    let first = stripedState ()
    let second = stripedState ()
    checkLine "1 つ目" bus first
    let expected = Array.sub first.FrameBuffer 0 256
    first.V <- 0us
    first.T <- 0us
    PpuBackground.catchUpFetch first bus 1 |> ignore

    for i in 0..31 do
        bus.Write(0x3F00us + uint16 i, byte (0x3F - i))

    checkLine "2 つ目" bus second
    PpuBackground.renderScanline first bus |> ignore
    Array.sub first.FrameBuffer 0 256 |> should equal expected
    checkLine "2 つ目の次" bus second
