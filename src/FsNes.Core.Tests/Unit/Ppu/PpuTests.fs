module FsNes.Core.Tests.Unit.Ppu.PpuTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private mkBus () = PpuBus([||], Horizontal)

[<Fact>]
let ``step は scanline 241 へラップするとき VBlank フラグを設定する`` () =
    let state =
        { PpuState.create () with
            Scanline = 240
            Cycle = 340 }

    let nmi = Ppu.step state (mkBus ())
    let state' = state // その場更新（Ppu.step の戻りは bool だけ）
    state'.Scanline |> should equal 241
    state'.Cycle |> should equal 0
    state'.Status &&& PpuState.VBlankFlag |> should equal PpuState.VBlankFlag
    nmi |> should equal false

[<Fact>]
let ``step は VBlank ラップ時に NmiEnable がセットされていれば NMI を生成する`` () =
    let state =
        { PpuState.create () with
            Scanline = 240
            Cycle = 340
            Ctrl = PpuState.NmiEnable }

    let nmi = Ppu.step state (mkBus ())
    nmi |> should equal true

[<Fact>]
let ``step は NmiEnable がクリアされているとき NMI を生成しない`` () =
    let state =
        { PpuState.create () with
            Scanline = 240
            Cycle = 340
            Ctrl = 0uy }

    let nmi = Ppu.step state (mkBus ())
    nmi |> should equal false

[<Fact>]
let ``step は preRender scanline 261 cycle 1 で VBlank フラグをクリアする`` () =
    let state =
        { PpuState.create () with
            Scanline = 261
            Cycle = 0
            Status = PpuState.VBlankFlag }

    Ppu.step state (mkBus ()) |> ignore
    let state' = state // その場更新（Ppu.step の戻りは bool だけ）
    state'.Cycle |> should equal 1
    state'.Status &&& PpuState.VBlankFlag |> should equal 0uy

[<Fact>]
let ``step は cycle カウンタを進める`` () =
    let state = { PpuState.create () with Cycle = 5 }
    Ppu.step state (mkBus ()) |> ignore
    let state' = state // その場更新（Ppu.step の戻りは bool だけ）
    state'.Cycle |> should equal 6

[<Fact>]
let ``step は cycle を 341 でラップし scanline をインクリメントする`` () =
    let state =
        { PpuState.create () with
            Scanline = 0
            Cycle = 340 }

    Ppu.step state (mkBus ()) |> ignore
    let state' = state // その場更新（Ppu.step の戻りは bool だけ）
    state'.Cycle |> should equal 0
    state'.Scanline |> should equal 1

[<Fact>]
let ``step は scanline を preRender から 0 へラップし FrameCount をインクリメントする`` () =
    let state =
        { PpuState.create () with
            Scanline = 261
            Cycle = 340
            FrameCount = 0UL }

    Ppu.step state (mkBus ()) |> ignore
    let state' = state // その場更新（Ppu.step の戻りは bool だけ）
    state'.Scanline |> should equal 0
    state'.Cycle |> should equal 0
    state'.FrameCount |> should equal 1UL

[<Fact>]
let ``tick は scanline 241 へラップした後 VBlank を設定する`` () =
    let state =
        { PpuState.create () with
            Scanline = 240
            Cycle = 340 }

    let state', _ = Ppu.tick state (mkBus ()) 1
    state'.Status &&& PpuState.VBlankFlag |> should equal PpuState.VBlankFlag

[<Fact>]
let ``tick は 1 フレーム分を完了し FrameCount をインクリメントする`` () =
    // 262 ライン × 341 ドット = 89342 ドット
    let state', _ = Ppu.tick (PpuState.create ()) (mkBus ()) (262 * 341)
    state'.FrameCount |> should equal 1UL
    state'.Scanline |> should equal 0
    state'.Cycle |> should equal 0

[<Fact>]
let ``tick は NmiEnable がセットされていれば VBlank で NMI を返す`` () =
    let state =
        { PpuState.create () with
            Scanline = 240
            Cycle = 340
            Ctrl = PpuState.NmiEnable }

    let _, anyNmi = Ppu.tick state (mkBus ()) 1
    anyNmi |> should equal true

[<Fact>]
let ``step は cycle 256 で OAM sprite を BG+sprite パイプライン経由で FrameBuffer に描画する`` () =
    // タイル 0 の 1 行目は、左端の 1 画素だけ色 1
    let chr = Array.zeroCreate<byte> 0x2000
    chr.[0] <- 0x80uy
    let bus = PpuBus(chr, Horizontal)
    // $3F11 はスプライトのパレット 0 の色 1
    bus.Write(0x3F11us, 0x16uy)

    let state = PpuState.create ()
    // スプライト 0 のほかは画面の外（Y=0xFF）
    for i in 0..63 do
        state.Oam.[i * 4] <- 0xFFuy
    // スプライト 0: Y=0（行 1 から）、X=8
    state.Oam.[0] <- 0uy
    state.Oam.[1] <- 0uy
    state.Oam.[2] <- 0uy
    state.Oam.[3] <- 8uy

    let state' =
        { state with
            Scanline = 1
            Cycle = 255
            Mask = 0x10uy } // スプライトだけ出す

    Ppu.step state' bus |> ignore
    let state'' = state' // その場更新（Ppu.step の戻りは bool だけ）
    state''.FrameBuffer.[1 * 256 + 8] |> should equal Palette.nesColors.[0x16]
