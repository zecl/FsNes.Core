module FsNes.Core.Tests.Unit.Input.PaddleTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// アルカノイドのパドル。ビットの並びは NESdev の Arkanoid controller の頁

/// ゲームと同じ手順：ストローブを 1 → 0 にしてから `$4017` を 8 回読み、指定の bit を上の桁から集める（反転を戻す）
let private readDial (bitIndex: int) (s: PaddleState) : int * PaddleState =
    let mutable st = s |> Paddle.writeStrobe 1uy |> Paddle.writeStrobe 0uy
    let mutable v = 0

    for _ in 1..8 do
        let st', bits = Paddle.read4017 st
        st <- st'
        v <- (v <<< 1) ||| (if bits &&& (1uy <<< bitIndex) = 0uy then 1 else 0)

    v, st

let private bits4016 (s: PaddleState) : byte =
    let struct (_, bits) = Paddle.read4016 s
    bits

[<Fact>]
let ``つまみの幅は 8 bit で 0xA0 段で、アルカノイドII の普通のパドルの 0x4D〜0xE2 がすべて届く`` () =
    Paddle.Right - Paddle.Left |> should equal 0xA0
    int (Paddle.dialOf 0) |> should equal 0x4D
    int (Paddle.dialOf 255) |> should be (greaterThanOrEqualTo 0xE2)

[<Fact>]
let ``マウスの X は右へ行くほど大きい値に写り、端は Left / Right`` () =
    Paddle.dialOf 0 |> should equal (byte Paddle.Left)
    Paddle.dialOf 255 |> should equal (byte Paddle.Right)
    Paddle.dialOf -10 |> should equal (byte Paddle.Left)
    Paddle.dialOf 999 |> should equal (byte Paddle.Right)
    int (Paddle.dialOf 128) |> should be (greaterThan Paddle.Left)
    int (Paddle.dialOf 128) |> should be (lessThan Paddle.Right)

[<Fact>]
let ``NES 版は $4017 の bit3 がボタン、bit4 に位置を上の桁から反転して出す`` () =
    let s = Paddle.attached NesPort2 |> Paddle.setInput 255 true
    let v, _ = readDial 4 s
    v |> should equal Paddle.Right

    let _, bits =
        Paddle.read4017 (s |> Paddle.writeStrobe 1uy |> Paddle.writeStrobe 0uy)

    bits &&& 0x08uy |> should equal 0x08uy
    bits4016 s |> should equal 0uy

    let v0, _ = readDial 4 (Paddle.attached NesPort2 |> Paddle.setInput 0 false)
    v0 |> should equal Paddle.Left

[<Fact>]
let ``Famicom 版は $4016 の bit1 がボタン、$4017 の bit1 に位置`` () =
    let s = Paddle.attached FamicomExpansion |> Paddle.setInput 0 true
    bits4016 s |> should equal 0x02uy
    bits4016 { s with Button = false } |> should equal 0uy
    let v, _ = readDial 1 s
    v |> should equal Paddle.Left

    let _, bits =
        Paddle.read4017 (s |> Paddle.writeStrobe 1uy |> Paddle.writeStrobe 0uy)

    bits &&& 0x08uy |> should equal 0uy

[<Fact>]
let ``ストローブ中は進まず上の桁のまま。刺さっていなければ何も出さない`` () =
    let s = Paddle.attached NesPort2 |> Paddle.setInput 0 true |> Paddle.writeStrobe 1uy
    let s1, b1 = Paddle.read4017 s
    let s2, b2 = Paddle.read4017 s1
    b2 |> should equal b1
    s2.Shift |> should equal s.Shift

    let off =
        Paddle.initial
        |> Paddle.setInput 0 true
        |> Paddle.writeStrobe 1uy
        |> Paddle.writeStrobe 0uy

    Paddle.read4017 off |> snd |> should equal 0uy
    bits4016 off |> should equal 0uy

// NES 2.0 の最小の ROM。byte 15 が既定の拡張機器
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

let private load (data: byte[]) =
    match NesEmulator.LoadRomBytes data with
    | Ok e -> e :> IExpansionInput
    | Error err -> failwithf "%A" err

[<Fact>]
let ``NES 2.0 の byte 15 が 0x0F なら NES 版、0x10 なら Famicom 版が刺さる。フロントからも刺せる`` () =
    (load (rom 0x0Fuy)).PaddleAttached |> should equal (Some NesPort2)
    (load (rom 0x10uy)).PaddleAttached |> should equal (Some FamicomExpansion)
    (load (rom 0uy)).PaddleAttached |> should equal None
    let x = load (rom 0uy)
    x.PaddleAttached <- Some NesPort2
    x.PaddleAttached |> should equal (Some NesPort2)
    x.SetPaddle(999, true)

[<Fact>]
let ``bus を通すと $4016 のストローブで取り込み、$4017 を 8 回読んで位置が戻る`` () =
    let bus =
        match INes.parse (rom 0x0Fuy) with
        | Ok cart -> Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
        | Error err -> failwithf "%A" err

    // 刺すのは NesMachine.loadRomBytes なので、Bus だけでは抜けたまま。ここでは手で刺す
    bus.Paddle.Attached |> should equal None
    bus.Paddle <- Paddle.attached NesPort2 |> Paddle.setInput 255 true
    Bus.write bus 0x4016us 1uy |> ignore
    Bus.write bus 0x4016us 0uy |> ignore
    let mutable v = 0

    for _ in 1..8 do
        let _, b = Bus.read bus 0x4017us
        b &&& 0x08uy |> should equal 0x08uy
        v <- (v <<< 1) ||| (if b &&& 0x10uy = 0uy then 1 else 0)

    v |> should equal Paddle.Right

let private busWith (kind: PaddleKind) (x: int) (button: bool) =
    let bus =
        match INes.parse (rom 0uy) with
        | Ok cart -> Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
        | Error err -> failwithf "%A" err

    bus.Paddle <- Paddle.attached kind |> Paddle.setInput x button
    bus

let private strobe (bus: BusState) =
    Bus.write bus 0x4016us 1uy |> ignore
    Bus.write bus 0x4016us 0uy |> ignore

/// 8 回読んで、bit3 がボタンと合うかを見ながら bit4 を上の桁から集める
let private readBus (bus: BusState) (port: uint16) (button: bool) =
    let mutable v = 0

    for _ in 1..8 do
        let _, b = Bus.read bus port
        b &&& 0x08uy |> should equal (if button then 0x08uy else 0uy)
        v <- (v <<< 1) ||| (if b &&& 0x10uy = 0uy then 1 else 0)

    v

[<Theory>]
[<InlineData(0, true)>]
[<InlineData(128, false)>]
[<InlineData(255, true)>]
let ``ポート 1 のパドルは $4016 から位置とボタンが読め、$4017 には出ない`` (x: int, button: bool) =
    let bus = busWith NesPort1 x button
    strobe bus

    for _ in 1..8 do
        let _, other = Bus.read bus 0x4017us
        other &&& 0x1Fuy |> should equal 0uy

    readBus bus 0x4016us button |> should equal (int (Paddle.dialOf x))
    strobe bus
    readBus bus 0x4016us button |> should equal (int (Paddle.dialOf x))

[<Fact>]
let ``ポート 2 のパドルは $4016 には出ず、$4016 を読んでも進まない`` () =
    let bus = busWith NesPort2 255 true
    strobe bus

    for _ in 1..8 do
        let _, other = Bus.read bus 0x4016us
        other &&& 0x1Euy |> should equal 0uy

    readBus bus 0x4017us true |> should equal Paddle.Right

[<Fact>]
let ``ポート 1 のパドルも、ストローブ中は進まず上の桁のまま`` () =
    let bus = busWith NesPort1 0 false
    Bus.write bus 0x4016us 1uy |> ignore

    for _ in 1..8 do
        let _, b = Bus.read bus 0x4016us
        b &&& 0x10uy |> should equal 0x10uy

    Bus.write bus 0x4016us 0uy |> ignore
    readBus bus 0x4016us false |> should equal Paddle.Left

[<Fact>]
let ``iNES 1.0 でも content CRC32 の表に載っている Arkanoid II (Japan) は Famicom 版が刺さる`` () =
    HeaderOverride.hasFamicomPaddleC 0x0F141525u |> should equal true
    // ザッパーの Duck Hunt (World) は載っていない
    HeaderOverride.hasFamicomPaddleC 0x24598791u |> should equal false

    HeaderOverride.hasFamicomPaddle (Array.zeroCreate (16 * 1024)) (Array.zeroCreate (8 * 1024))
    |> should equal false
