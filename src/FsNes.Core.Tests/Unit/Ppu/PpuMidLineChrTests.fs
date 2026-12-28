module FsNes.Core.Tests.Unit.Ppu.PpuMidLineChrTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// 実機は 1 ラインを左から順に読むので、途中で CHR のバンクが替わっても、読み終えた左側のタイルは前の絵のまま
// ここでは 1 ラインを cycle 256 でまとめて描くので、切り替えの前に catchUpFetch でそこまでのタイルを読んでおく

/// CHR-RAM の PpuBus。パターンを書き換えて、途中で CHR が替わったことにする
let private mkBus () = PpuBus([||], Horizontal)

/// BG 有効・左端 8px も表示・fineX=0。全部のマスがタイル 0
let private mkState () =
    { PpuState.create () with
        Mask = PpuState.MaskBgEnable ||| PpuState.MaskBgLeftClip
        Scanline = 0
        V = 0us
        T = 0us
        X = 0uy }

/// タイル 0 の 1 行目の下の面。上の面は 0 なので、色は 0 か 1
let private setTile0Row0 (bus: PpuBus) (value: byte) = bus.Write(0x0000us, value)

/// $3F00=背景（黒 $0F）、$3F01=色 1（白 $30）
let private setPalette (bus: PpuBus) =
    bus.Write(0x3F00us, 0x0Fuy)
    bus.Write(0x3F01us, 0x30uy)

let private black = Palette.nesColors.[0x0F]
let private white = Palette.nesColors.[0x30]

[<Fact>]
let ``catchUpFetch を呼ばなければ、ライン全体が最後の CHR の内容で描かれる`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy // 白
    setTile0Row0 bus 0x00uy // 描く前に黒へ
    let st = PpuBackground.renderScanline (mkState ()) bus
    st.FrameBuffer.[0] |> should equal black
    st.FrameBuffer.[255] |> should equal black

[<Fact>]
let ``catchUpFetch: 切替前にフェッチ済みの左側は旧 CHR・以降は新 CHR で描かれる`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy // 前のバンクの代わりに白

    // タイル 0-15（左 128px）を先に読む
    let st1 = PpuBackground.catchUpFetch (mkState ()) bus 16

    setTile0Row0 bus 0x00uy // ここで CHR が替わった代わりに黒

    let st2 = PpuBackground.renderScanline st1 bus

    st2.FrameBuffer.[0] |> should equal white
    st2.FrameBuffer.[127] |> should equal white
    st2.FrameBuffer.[128] |> should equal black
    st2.FrameBuffer.[255] |> should equal black

[<Fact>]
let ``catchUpFetch: 1 ライン中に複数回切り替わっても各区間が保たれる`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy // 区間1 = 白
    let st1 = PpuBackground.catchUpFetch (mkState ()) bus 8 // tile 0-7（0-63px）
    setTile0Row0 bus 0x00uy // 区間2 = 黒
    let st2 = PpuBackground.catchUpFetch st1 bus 16 // tile 8-15（64-127px）
    setTile0Row0 bus 0xFFuy // 区間3 = 白
    let st3 = PpuBackground.renderScanline st2 bus // 残り tile 16-32（128-255px）

    st3.FrameBuffer.[0] |> should equal white // 区間1
    st3.FrameBuffer.[63] |> should equal white
    st3.FrameBuffer.[64] |> should equal black // 区間2
    st3.FrameBuffer.[127] |> should equal black
    st3.FrameBuffer.[128] |> should equal white // 区間3
    st3.FrameBuffer.[255] |> should equal white

[<Fact>]
let ``catchUpFetch: 同じタイルまで二重に呼んでも進まない（冪等）`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy
    let st1 = PpuBackground.catchUpFetch (mkState ()) bus 16
    let st2 = PpuBackground.catchUpFetch st1 bus 16 // 同じ位置
    setTile0Row0 bus 0x00uy
    let st3 = PpuBackground.renderScanline st2 bus
    // 境目は 128px のまま
    st3.FrameBuffer.[127] |> should equal white
    st3.FrameBuffer.[128] |> should equal black

[<Fact>]
let ``catchUpFetch: ライン跨ぎで cursor がリセットされる`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy
    let st1 = PpuBackground.catchUpFetch (mkState ()) bus 24
    let st2 = PpuBackground.renderScanline st1 bus
    // 位置が残っていなければ、次のラインは全部黒になる
    setTile0Row0 bus 0x00uy
    let st3 = PpuBackground.renderScanline { st2 with Scanline = 1 } bus
    st3.FrameBuffer.[256 + 0] |> should equal black
    st3.FrameBuffer.[256 + 255] |> should equal black

[<Fact>]
let ``catchUpFetch: BG 無効時は何もしない（描画回路が止まっている）`` () =
    let bus = mkBus ()
    setPalette bus
    setTile0Row0 bus 0xFFuy

    let st = { mkState () with Mask = 0uy } // どちらも切る

    let st1 = PpuBackground.catchUpFetch st bus 16
    let st2 = PpuBackground.renderScanline st1 bus
    st2.FrameBuffer.[0] |> should equal black
    st2.FrameBuffer.[255] |> should equal black
