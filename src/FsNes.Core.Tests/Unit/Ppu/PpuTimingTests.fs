module FsNes.Core.Tests.Unit.Ppu.PpuTimingTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private st (f: PpuState -> PpuState) : PpuState = f (PpuState.create ())

[<Fact>]
let ``visiblePhase: 各フェーズの境界サイクル`` () =
    PpuTiming.visiblePhase 0 |> should equal PpuTiming.Idle
    PpuTiming.visiblePhase 1 |> should equal PpuTiming.BgRender
    PpuTiming.visiblePhase 256 |> should equal PpuTiming.BgRender
    PpuTiming.visiblePhase 257 |> should equal PpuTiming.SpriteEval
    PpuTiming.visiblePhase 320 |> should equal PpuTiming.SpriteEval
    PpuTiming.visiblePhase 321 |> should equal PpuTiming.Prefetch
    PpuTiming.visiblePhase 336 |> should equal PpuTiming.Prefetch
    PpuTiming.visiblePhase 337 |> should equal PpuTiming.Dummy
    PpuTiming.visiblePhase 340 |> should equal PpuTiming.Dummy

[<Fact>]
let ``advanceClock: ライン内はサイクルを1進め NMI は立てない`` () =
    let s = st (fun s -> { s with Scanline = 100; Cycle = 50 })
    let nmi = PpuTiming.advanceClock s
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Cycle |> should equal 51
    s'.Scanline |> should equal 100
    nmi |> should be False

[<Fact>]
let ``advanceClock: cycle 340→341 で次スキャンラインへ wrap（Cycle=0）`` () =
    let s = st (fun s -> { s with Scanline = 100; Cycle = 340 })
    PpuTiming.advanceClock s |> ignore
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Scanline |> should equal 101
    s'.Cycle |> should equal 0

[<Fact>]
let ``advanceClock: scanline 241 進入で VBlank フラグを立て NmiEnable 時は NMI を返す`` () =
    let s =
        st (fun s ->
            { s with
                Scanline = 240
                Cycle = 340
                Ctrl = PpuState.NmiEnable })

    let nmi = PpuTiming.advanceClock s
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Scanline |> should equal 241
    s'.Cycle |> should equal 0
    (s'.Status &&& PpuState.VBlankFlag) |> should equal PpuState.VBlankFlag
    nmi |> should be True

[<Fact>]
let ``advanceClock: NmiEnable 無しなら VBlank は立つが NMI は返さない`` () =
    let s =
        st (fun s ->
            { s with
                Scanline = 240
                Cycle = 340
                Ctrl = 0uy })

    let nmi = PpuTiming.advanceClock s
    let s' = s // その場更新（戻り値は bool だけ）
    (s'.Status &&& PpuState.VBlankFlag) |> should equal PpuState.VBlankFlag
    nmi |> should be False

[<Fact>]
let ``advanceClock: VBlank 開始でフレームスクロールをラッチする`` () =
    let s =
        st (fun s ->
            { s with
                Scanline = 240
                Cycle = 340
                ScrollX = 0x55uy
                ScrollY = 0x66uy
                Ctrl = PpuState.NmiEnable ||| 0x02uy })

    PpuTiming.advanceClock s |> ignore
    let s' = s // その場更新（戻り値は bool だけ）
    s'.FrameScrollX |> should equal 0x55uy
    s'.FrameScrollY |> should equal 0x66uy
    s'.FrameScrollNt |> should equal 0x02uy // Ctrl &&& 0x03

[<Fact>]
let ``advanceClock: pre-render 行(261) cycle 1 で VBlank フラグをクリア`` () =
    let s =
        st (fun s ->
            { s with
                Scanline = 261
                Cycle = 0
                Status = PpuState.VBlankFlag })

    PpuTiming.advanceClock s |> ignore
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Cycle |> should equal 1
    (s'.Status &&& PpuState.VBlankFlag) |> should equal 0uy

[<Fact>]
let ``advanceClock: pre-render 行進入で sprite0-hit/overflow をクリア（VBlank は保持）`` () =
    let s =
        st (fun s ->
            { s with
                Scanline = 260
                Cycle = 340
                Status = PpuState.SpriteZeroHit ||| PpuState.SpriteOverflow ||| PpuState.VBlankFlag })

    PpuTiming.advanceClock s |> ignore
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Scanline |> should equal 261
    (s'.Status &&& PpuState.SpriteZeroHit) |> should equal 0uy
    (s'.Status &&& PpuState.SpriteOverflow) |> should equal 0uy
    (s'.Status &&& PpuState.VBlankFlag) |> should equal PpuState.VBlankFlag // 保持

[<Fact>]
let ``advanceClock: pre-render 末尾から scanline 0 へ戻り FrameCount を進める`` () =
    // 偶数フレームなら、1 ドットの短縮は起きない
    let s =
        st (fun s ->
            { s with
                Scanline = 261
                Cycle = 340
                FrameCount = 4UL })

    PpuTiming.advanceClock s |> ignore
    let s' = s // その場更新（戻り値は bool だけ）
    s'.Scanline |> should equal 0
    s'.Cycle |> should equal 0
    s'.FrameCount |> should equal 5UL

let private preRenderAt330 (frame: uint64) (mask: byte) =
    st (fun s ->
        { s with
            Scanline = 261
            Cycle = 330
            FrameCount = frame
            Mask = mask })

let private steps (n: int) (s: PpuState) =
    for _ in 1..n do
        PpuTiming.advanceClock s |> ignore

[<Theory>]
[<InlineData(PpuState.MaskBgEnable)>]
[<InlineData(PpuState.MaskSprEnable)>]
[<InlineData(PpuState.MaskBgEnable ||| PpuState.MaskSprEnable)>]
let ``advanceClock: 奇数フレームで背景かスプライトが有効なら pre-render 行が 1 ドット短い`` (mask: byte) =
    let s = preRenderAt330 1UL mask
    steps 9 s
    (s.Scanline, s.Cycle) |> should equal (261, 340)
    steps 1 s
    (s.Scanline, s.Cycle) |> should equal (0, 0)
    s.FrameCount |> should equal 2UL

[<Theory>]
[<InlineData(2UL, true)>]
[<InlineData(1UL, false)>]
let ``advanceClock: 偶数フレームか描画が無効なら短くならない`` (frame: uint64, bg: bool) =
    let s = preRenderAt330 frame (if bg then PpuState.MaskBgEnable else 0uy)
    steps 10 s
    (s.Scanline, s.Cycle) |> should equal (261, 340)

[<Theory>]
[<InlineData(7, true, 0)>]
[<InlineData(7, false, 340)>]
[<InlineData(8, true, 340)>]
[<InlineData(8, false, 0)>]
let ``advanceClock: 飛ばすかどうかはドット 338 へ進むときの BG で決まる`` (before: int, bgAfter: bool, cycle: int) =
    let mask on =
        if on then PpuState.MaskBgEnable else 0uy

    let s = preRenderAt330 1UL (mask (not bgAfter))
    steps before s
    s.Mask <- mask bgAfter
    steps (10 - before) s
    s.Cycle |> should equal cycle

[<Fact>]
let ``applyPreRender: cycle 280-304・レンダリング有効で V に T の垂直ビットをコピー`` () =
    let mk () =
        st (fun s ->
            { s with
                V = 0x0000us
                T = 0x7BE0us // 垂直の成分の bit を全部立てる
                Mask = PpuState.MaskBgEnable })

    let s = mk ()
    let expected = PpuBackground.copyVertical s.V s.T

    // 範囲の中
    (PpuTiming.applyPreRender s 290).V |> should equal expected
    // 範囲の外
    (PpuTiming.applyPreRender (mk ()) 279).V |> should equal 0x0000us
    (PpuTiming.applyPreRender (mk ()) 305).V |> should equal 0x0000us

[<Fact>]
let ``applyPreRender: レンダリング無効なら範囲内でも不変`` () =
    let s =
        st (fun s ->
            { s with
                V = 0x0000us
                T = 0x7BE0us
                Mask = 0uy })

    (PpuTiming.applyPreRender s 290).V |> should equal 0x0000us

[<Fact>]
let ``simulateAdvance: 341 tick で丸1ライン進む（scanline 0→1・cycle 0）`` () =
    let s = st (fun s -> { s with Scanline = 0; Cycle = 0 })
    let s' = PpuTiming.simulateAdvance s 341
    s'.Scanline |> should equal 1
    s'.Cycle |> should equal 0

let private spriteFetch (ctrl: byte) (tiles: byte list) (dot: int) =
    let s =
        st (fun s ->
            { s with
                Mask = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable
                Ctrl = ctrl
                Scanline = 20
                Cycle = dot })

    Array.fill s.Oam 0 256 0xF0uy

    tiles
    |> List.iteri (fun i t ->
        s.Oam.[i * 4] <- 15uy
        s.Oam.[i * 4 + 1] <- t)

    PpuTiming.addressA12 s

[<Fact>]
let ``addressA12: 8x16 のスプライトは枠ごとのタイルの bit0 で決まり、空きの枠は 1`` () =
    let tall = PpuState.CtrlSpriteSize
    spriteFetch tall [ 0x02uy; 0x03uy ] 261 |> should be False
    spriteFetch tall [ 0x02uy; 0x03uy ] 269 |> should be True
    spriteFetch tall [ 0x02uy; 0x03uy ] 277 |> should be True
    spriteFetch tall [ 0x02uy; 0x03uy ] 266 |> should be False

    spriteFetch (tall ||| PpuState.CtrlSpritePattern) [ 0x02uy ] 261
    |> should be False

[<Fact>]
let ``addressA12: 8x8 のスプライトはタイルによらず制御レジスタの bit3`` () =
    spriteFetch 0uy [ 0x03uy ] 261 |> should be False
    spriteFetch PpuState.CtrlSpritePattern [ 0x02uy ] 261 |> should be True
