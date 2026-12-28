module FsNes.Core.Tests.Unit.Ppu.PalettePresetTests

open System
open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// Palette.presets の表を、元の式や表から計算し直して確かめる

// 2C02 の端子電圧（mV・75Ω 終端・NESdev「NTSC video」の実測値）。添字は輝度の段（$0x..$3x）。
let private low = [| 228.0; 312.0; 552.0; 880.0 |]
let private high = [| 616.0; 840.0; 1100.0; 1100.0 |]
let private black, white = 312.0, 1100.0

/// 1 画素ぶん（12 相）の矩形波を YUV に復調して ARGB にする。色 N（1..12）は相 N から 6 相のあいだ high。
/// 色 0 は high だけ、$D は low だけ、$E / $F は黒。相 8（カラーバースト）を 180 度に置き、色相を hueDeg 回す。
let private ntsc (saturation: float) (hueDeg: float) (index: int) : uint32 =
    let hue = index &&& 0x0F
    let row = (index >>> 4) &&& 3

    let level p =
        match hue with
        | 0 -> high.[row]
        | 0xD -> low.[row]
        | 0xE
        | 0xF -> black
        | h -> if (p - h + 12) % 12 < 6 then high.[row] else low.[row]

    let mutable y = 0.0
    let mutable a = 0.0
    let mutable b = 0.0

    for p in 0..11 do
        let v = (level p - black) / (white - black)
        let ang = float (p - 8) * Math.PI / 6.0 + Math.PI + hueDeg * Math.PI / 180.0
        y <- y + v
        a <- a + v * cos ang
        b <- b + v * sin ang

    y <- y / 12.0
    let u = 2.0 * a / 12.0 * saturation
    let v = 2.0 * b / 12.0 * saturation
    let r = y + 1.139883 * v
    let g = y - 0.394642 * u - 0.580622 * v
    let bl = y + 2.032062 * u

    let c x =
        uint32 (Math.Round(255.0 * Math.Clamp(x, 0.0, 1.0)))

    0xFF000000u ||| (c r <<< 16) ||| (c g <<< 8) ||| c bl

// 2C03 / 2C05 の表（NESdev「PPU palettes」）。RGB 各 3 bit。
let private rgb2C03 =
    [| "333"
       "014"
       "006"
       "326"
       "403"
       "503"
       "510"
       "420"
       "320"
       "120"
       "031"
       "040"
       "022"
       "000"
       "000"
       "000"
       "555"
       "036"
       "027"
       "407"
       "507"
       "704"
       "700"
       "630"
       "430"
       "140"
       "040"
       "053"
       "044"
       "000"
       "000"
       "000"
       "777"
       "357"
       "447"
       "637"
       "707"
       "737"
       "740"
       "750"
       "660"
       "360"
       "070"
       "276"
       "077"
       "000"
       "000"
       "000"
       "777"
       "567"
       "657"
       "757"
       "747"
       "755"
       "764"
       "772"
       "773"
       "572"
       "473"
       "276"
       "467"
       "000"
       "000"
       "000" |]

let private rms (a: uint32[]) (b: uint32[]) =
    let mutable e = 0.0

    for i in 0..63 do
        for sh in [ 16; 8; 0 ] do
            let d = float (int ((a.[i] >>> sh) &&& 0xFFu) - int ((b.[i] >>> sh) &&& 0xFFu))
            e <- e + d * d

    sqrt (e / 192.0)

[<Fact>]
let ``鮮やか は彩度 1.25 で計算した 64 色と一致する`` () =
    Palette.vivid |> should equal (Array.init 64 (ntsc 1.25 -87.0))

[<Fact>]
let ``モノクロ は彩度 0 で計算した 64 色と一致する`` () =
    Palette.mono |> should equal (Array.init 64 (ntsc 0.0 -87.0))

[<Fact>]
let ``RGB PPU は 2C03 の表の 3 bit を 255 / 7 倍した 64 色と一致する`` () =
    let conv (s: string) =
        let c (ch: char) =
            uint32 (Math.Round(float (int ch - int '0') * 255.0 / 7.0))

        0xFF000000u ||| (c s.[0] <<< 16) ||| (c s.[1] <<< 8) ||| c s.[2]

    Palette.rgbPpu |> should equal (Array.map conv rgb2C03)

[<Fact>]
let ``GB 風 は mono の明るさで #0F380F から #9BBC0F までをつなぐ`` () =
    // 端は GB の最も濃い緑と最も薄い緑。mono の黒（$0F）と白（$20）がそのまま端に来る。
    Palette.gb.[0x0F] |> should equal 0xFF0F380Fu
    Palette.gb.[0x20] |> should equal 0xFF9BBC0Fu

    // 明るさの順は mono と同じ（緑成分で比べる）。緑がいちばん強く、青は動かない
    for i in 0..63 do
        for j in 0..63 do
            if (Palette.mono.[i] &&& 0xFFu) < (Palette.mono.[j] &&& 0xFFu) then
                ((Palette.gb.[i] >>> 8) &&& 0xFFu)
                |> should be (lessThanOrEqualTo ((Palette.gb.[j] >>> 8) &&& 0xFFu))

        let c = Palette.gb.[i]
        ((c >>> 8) &&& 0xFFu) |> should be (greaterThanOrEqualTo ((c >>> 16) &&& 0xFFu))
        (c &&& 0xFFu) |> should equal 0x0Fu

[<Fact>]
let ``同じ計算を彩度 0.79 にすると既定の nesColors にいちばん寄る色相は -87 度から 3 度以内`` () =
    // 鮮やか / モノクロが既定と同じ色相の計算だと言える根拠。RMS は 8.3 で、完全一致は 64 色中 16 色。
    let best =
        List.init 101 (fun i -> -110.0 + 0.5 * float i)
        |> List.minBy (fun h -> rms (Array.init 64 (ntsc 0.79 h)) Palette.nesColors)

    abs (best + 87.0) |> should be (lessThanOrEqualTo 3.0)

    rms (Array.init 64 (ntsc 0.79 -87.0)) Palette.nesColors
    |> should be (lessThan 8.5)

[<Fact>]
let ``並びの先頭は既定で、どれも 64 色・α は 0xFF・名前は ASCII で重ならない`` () =
    Object.ReferenceEquals(snd Palette.presets.[0], Palette.nesColors)
    |> should equal true

    for name, pal in Palette.presets do
        pal.Length |> should equal 64

        for c in pal do
            c >>> 24 |> should equal 0xFFu

        name |> Seq.forall (fun ch -> ch >= ' ' && ch <= '~') |> should equal true

    Palette.presets
    |> Array.map fst
    |> Array.distinct
    |> Array.length
    |> should equal Palette.presets.Length
