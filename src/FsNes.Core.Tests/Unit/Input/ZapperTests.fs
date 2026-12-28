module FsNes.Core.Tests.Unit.Input.ZapperTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// ザッパー。光は狙った行を描き終えたあとに見え、見える長さは明るさで変わる。
// 白 26 ライン、明るい灰 24、暗い灰 19（出典: NESdev Zapper）。
// 段の境目はパレットの灰 $00（98）・$10（171）・$20（255）と黒（0）の中点。
let private black = 0xFF000000u
let private white = 0xFFFFFFFFu

let private frame (bright: (int * int) list) =
    let f = Array.create (256 * 240) black

    for x, y in bright do
        f.[y * 256 + x] <- white

    f

let private aim x y =
    Zapper.attached |> Zapper.setInput x y false

[<Fact>]
let ``引き金は bit4、光は bit3 の反転。刺さっていなければ 0`` () =
    Zapper.readBits false (Zapper.attached |> Zapper.setInput 0 0 true)
    |> should equal 0x18uy

    Zapper.readBits true (Zapper.attached |> Zapper.setInput 0 0 true)
    |> should equal 0x10uy

    Zapper.readBits false Zapper.attached |> should equal 0x08uy
    Zapper.readBits true Zapper.attached |> should equal 0uy

    Zapper.readBits true (Zapper.initial |> Zapper.setInput 0 0 true)
    |> should equal 0uy

[<Fact>]
let ``白は狙った行を描き終えてから 26 ライン見える。描く前と 26 ライン後は見ない`` () =
    let f = frame [ 100, 50 ]
    let s = aim 100 50
    Zapper.seesLight f 49 340 s |> should equal false
    Zapper.seesLight f 50 255 s |> should equal false
    Zapper.seesLight f 50 256 s |> should equal true
    Zapper.seesLight f 75 0 s |> should equal true
    Zapper.seesLight f 76 0 s |> should equal false

[<Theory>]
[<InlineData(0xFFFFFFFFu, 26)>]
[<InlineData(0xFFABABABu, 24)>]
[<InlineData(0xFF626262u, 19)>]
[<InlineData(0xFF000000u, 0)>]
let ``光る長さはパレットの白・明るい灰・暗い灰・黒で 26・24・19・0 ライン`` (pixel: uint32) (lines: int) =
    Zapper.litLines pixel |> should equal lines
    let s = aim 10 10
    let f = frame []
    f.[10 * 256 + 10] <- pixel
    Zapper.seesLight f (10 + lines - 1) 0 s |> should equal (lines > 0)
    Zapper.seesLight f (10 + lines) 0 s |> should equal false

[<Fact>]
let ``段の境目は灰と黒の中点。明るさは RGB の平均で、並びに依らない`` () =
    Zapper.litLines 0xFF313131u |> should equal 19
    Zapper.litLines 0xFF303030u |> should equal 0
    Zapper.litLines 0xFF868686u |> should equal 24
    Zapper.litLines 0xFF858585u |> should equal 19
    Zapper.litLines 0xFFD5D5D5u |> should equal 26
    Zapper.litLines 0xFFD4D4D4u |> should equal 24
    Zapper.luma 0xFF0000FFu |> should equal (Zapper.luma 0xFFFF0000u)

[<Fact>]
let ``刺さっていなければ光も見ない。座標は画面の範囲へ丸める`` () =
    let f = frame [ 255, 239 ]

    Zapper.seesLight f 241 0 (Zapper.initial |> Zapper.setInput 255 239 false)
    |> should equal false

    let s = Zapper.attached |> Zapper.setInput 999 999 false
    s.X |> should equal 255
    s.Y |> should equal 239
    Zapper.seesLight f 241 0 s |> should equal true

// NES 2.0 の最小の ROM。PRG 16KB、CHR 8KB、mapper 0。byte 15 が既定の拡張機器
let private rom (expansion: byte) =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 1uy
    header.[5] <- 1uy
    header.[7] <- 0x08uy
    header.[15] <- expansion
    Array.concat [ header; Array.zeroCreate (16 * 1024); Array.zeroCreate (8 * 1024) ]

let private busOf (data: byte[]) =
    match INes.parse data with
    | Ok cart -> Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
    | Error err -> failwithf "%A" err

let private load (data: byte[]) =
    match NesEmulator.LoadRomBytes data with
    | Ok e -> e :> IExpansionInput
    | Error err -> failwithf "%A" err

[<Fact>]
let ``NES 2.0 の byte 15 が 8 か 9 なら刺さる。0 と iNES 1.0 は刺さらない`` () =
    INes.defaultExpansion (rom 8uy) |> should equal (Some 8)
    (load (rom 8uy)).ZapperAttached |> should equal true
    (load (rom 9uy)).ZapperAttached |> should equal true
    (load (rom 0uy)).ZapperAttached |> should equal false
    let ines1 = rom 8uy
    ines1.[7] <- 0uy
    ines1.[15] <- 0uy
    INes.defaultExpansion ines1 |> should equal None
    (load ines1).ZapperAttached |> should equal false

[<Fact>]
let ``byte 15 は 7 bit で読む。$48 を $08 と取り違えて Zapper を刺さない`` () =
    INes.defaultExpansion (rom 0x48uy) |> should equal (Some 0x48)
    (load (rom 0x48uy)).ZapperAttached |> should equal false
    INes.defaultExpansion (rom 0xC8uy) |> should equal (Some 0x48)

[<Fact>]
let ``刺さっていれば $4017 に引き金と光が乗る。抜けば 1 bit も変わらない`` () =
    let bus = busOf (rom 0uy)
    bus.Zapper.Attached |> should equal false
    bus.Zapper <- Zapper.attached |> Zapper.setInput 10 10 true
    // 電源を入れた直後は 0 行目なので、10 行目はまだ描いていない＝光は見ていない（bit3 が 1）
    let _, v = Bus.read bus 0x4017us
    v &&& 0x18uy |> should equal 0x18uy
    // PPU を 20 行目まで進め、狙った画素を白くすると見る（bit3 が 0）。配線で Scanline と Cycle を取り違えると見ない
    bus.Ppu.Scanline <- 20
    bus.Ppu.Cycle <- 0
    bus.Ppu.FrameBuffer.[10 * 256 + 10] <- white
    let _, v = Bus.read bus 0x4017us
    v &&& 0x18uy |> should equal 0x10uy
    bus.Zapper <- { bus.Zapper with Attached = false }
    let _, v = Bus.read bus 0x4017us
    v &&& 0x18uy |> should equal 0uy

[<Fact>]
let ``iNES 1.0 はヘッダに無いので、フロントが IExpansionInput で刺す`` () =
    let x = load (rom 0uy)
    x.ZapperAttached |> should equal false
    x.ZapperAttached <- true
    x.ZapperAttached |> should equal true
    x.SetZapper(300, -5, true)
    x.ZapperAttached |> should equal true

[<Fact>]
let ``iNES 1.0 でも content CRC32 の表に載っている 3 本は刺さる`` () =
    // Duck Hunt (World) / Hogan's Alley (World) / Wild Gunman (World) (Rev A)
    [ 0x24598791u; 0xFF24D794u; 0x5112DC21u ]
    |> List.iter (fun crc -> HeaderOverride.hasZapperC crc |> should equal true)
    // ハイパーショットの Hyper Olympic (Japan) は載っていない
    HeaderOverride.hasZapperC 0x980BE936u |> should equal false

    HeaderOverride.hasZapper (Array.zeroCreate (16 * 1024)) (Array.zeroCreate (8 * 1024))
    |> should equal false
