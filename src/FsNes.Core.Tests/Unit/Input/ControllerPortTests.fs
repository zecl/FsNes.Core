module FsNes.Core.Tests.Unit.Input.ControllerPortTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Apu
open FsNes.Core.Input

let private mkState () =
    let ppu = PpuState.create ()
    let ppuBus = PpuBus([||], Horizontal)

    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate 0x8000
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart Nrom ppu ppuBus

/// $4016 へ 1→0 を書いて両ポートを同時にラッチする。
let private strobeBoth (state: BusState) : BusState =
    let s1 = Bus.write state 0x4016us 1uy
    Bus.write s1 0x4016us 0uy

/// 指定アドレスから 8 回読み、bit0 の列（A B Select Start Up Down Left Right の順）を返す。
let private readSerial (state: BusState) (port: uint16) : BusState * byte list =
    let mutable s = state

    let bits =
        [ for _ in 0..7 do
              let s', v = Bus.read s port
              s <- s'
              yield v &&& 1uy ]

    s, bits

[<Fact>]
let ``$4016 と $4017 は独立にラッチされ互いのボタンを混ぜない`` () =
    let state = mkState ()
    // 1P は A(bit0) のみ、2P は Right(bit7) のみ押下。
    Bus.setInput state 0 0b0000_0001uy
    Bus.setInput state 1 0b1000_0000uy

    let latched = strobeBoth state
    let afterP1, p1 = readSerial latched 0x4016us
    let _, p2 = readSerial afterP1 0x4017us

    p1 |> should equal [ 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy ]
    p2 |> should equal [ 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 1uy ]

[<Fact>]
let ``1P だけ押しても $4017 は全ビット 0 を返す`` () =
    let state = mkState ()
    Bus.setInput state 0 0b1111_1111uy // 1P 全押し・2P は初期値 0

    let latched = strobeBoth state
    let _, p2 = readSerial latched 0x4017us

    p2 |> should equal (List.replicate 8 0uy)

[<Fact>]
let ``$4016 の write は 2P もストローブする（$4017 のシフト位置が戻る）`` () =
    let state = mkState ()
    // 2P は Start（bit3）だけ。ストローブが 2P に届かなければ、2 周目で Start を読めない
    Bus.setInput state 1 0b0000_1000uy

    let latched = strobeBoth state
    let afterFirst, first = readSerial latched 0x4017us
    let relatched = strobeBoth afterFirst
    let _, second = readSerial relatched 0x4017us

    first |> should equal [ 0uy; 0uy; 0uy; 1uy; 0uy; 0uy; 0uy; 0uy ]
    second |> should equal first

/// 8 回読み、マスクせずに並べる。LDA $4016 と同じく、番地の上位の $40 がバスに乗ってから読む
let private readRaw (state: BusState) (port: uint16) : BusState * byte list =
    let mutable s = state

    let values =
        [ for _ in 0..7 do
              s.DataBus <- 0x40uy
              let s', v = Bus.read s port
              s <- s'
              yield v ]

    s, values

[<Fact>]
let ``$4017 read は bit0 が 2P シリアル・bit1-4 は非対応 ROM で 0・bit5-7 が open bus`` () =
    // bit7-5 には番地の上位 $40 の 010 が残る
    let state = mkState ()
    Bus.setInput state 1 0b1000_0001uy // 2P に A(bit0) と Right(bit7)

    let latched = strobeBoth state
    let _, raw = readRaw latched 0x4017us

    raw
    |> should equal [ 0x41uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x41uy ]

[<Fact>]
let ``2P 未押下なら $4017 read の下位 5bit は全て 0`` () =
    let state = mkState ()
    let latched = strobeBoth state
    let _, raw = readRaw latched 0x4017us

    raw |> List.map (fun v -> v &&& 0x1Fuy) |> should equal (List.replicate 8 0uy)

[<Fact>]
let ``$4016 と $4017 はどちらも open bus に 010 を返す`` () =
    let state = mkState ()
    let latched = strobeBoth state

    let _, raw16 = readRaw latched 0x4016us
    let _, raw17 = readRaw latched 0x4017us

    raw16
    |> List.map (fun v -> v &&& 0xE0uy)
    |> should equal (List.replicate 8 0x40uy)

    raw17
    |> List.map (fun v -> v &&& 0xE0uy)
    |> should equal (List.replicate 8 0x40uy)

[<Fact>]
let ``$4016 read は bit0 が 1P シリアル・bit5-7 が open bus の 010`` () =
    let state = mkState ()
    Bus.setInput state 0 0b1000_0001uy

    let latched = strobeBoth state
    let _, raw = readRaw latched 0x4016us

    // 1P は A（bit0）と Right（bit7）なので、bit0 は 1,0,0,0,0,0,0,1。毎回 open bus の 0x40 が乗る
    raw
    |> should equal [ 0x41uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x40uy; 0x41uy ]

[<Fact>]
let ``$4016 の下位 5bit は 1P シリアルだけになる`` () =
    let state = mkState ()
    Bus.setInput state 0 0b1000_0001uy

    let latched = strobeBoth state
    let _, raw = readRaw latched 0x4016us

    raw
    |> List.map (fun v -> v &&& 0x1Fuy)
    |> should equal [ 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 1uy ]

// $4017 の bit0 は 2P の標準コントローラー、bit1〜4 はハイパーショットで、OR で合わさる

/// ハイパーショットが接続された BusState を作る。
let private withHyperShot (state: BusState) : BusState =
    { state with
        HyperShot = HyperShot.attached }

[<Fact>]
let ``ハイパーショット有効でも $4017 の bit0 は無効時と 1bit も変わらない`` () =
    let expected =
        let s = mkState ()
        Bus.setInput s 1 0b1000_0001uy // 2P に A と Right
        let _, raw = readRaw (strobeBoth s) 0x4017us
        raw |> List.map (fun v -> v &&& 1uy)

    let actual =
        let s = mkState () |> withHyperShot
        Bus.setInput s 1 0b1000_0001uy
        // 1P も 2P も Run と Jump を全部押す
        let s =
            { s with
                HyperShot = s.HyperShot |> HyperShot.setInput 0 true true |> HyperShot.setInput 1 true true }

        let s = Bus.write s 0x4016us 0x00uy // 両方 enable（実 ROM が書く値）
        let _, raw = readRaw (strobeBoth s) 0x4017us
        raw |> List.map (fun v -> v &&& 1uy)

    actual |> should equal expected

[<Fact>]
let ``ハイパーショットのビットは bit1〜4 にだけ出る`` () =
    let s = mkState () |> withHyperShot

    let s =
        { s with
            HyperShot = s.HyperShot |> HyperShot.setInput 0 true true }

    let s = Bus.write s 0x4016us 0x00uy
    let _, raw = readRaw (strobeBoth s) 0x4017us

    // 1P の Run と Jump は bit1 と bit2 で 0x06。上位は open bus の 0x40
    raw |> should equal (List.replicate 8 (0x40uy ||| 0x06uy))

    raw
    |> List.map (fun v -> v &&& 0x1Fuy)
    |> should equal (List.replicate 8 0x06uy)

[<Fact>]
let ``非対応 ROM では、ハイパーショットを押しても $4017 の下位 5bit は 2P シリアルだけ`` () =
    let s = mkState ()
    Bus.setInput s 1 0b1000_0001uy

    let s =
        { s with
            HyperShot = s.HyperShot |> HyperShot.setInput 0 true true }

    let s = Bus.write s 0x4016us 0x00uy
    let _, raw = readRaw (strobeBoth s) 0x4017us

    raw
    |> List.map (fun v -> v &&& 0x1Fuy)
    |> should equal [ 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 1uy ]

[<Fact>]
let ``$4016 write の bit1_2 を解釈してもストローブ挙動は変わらない`` () =
    // enable の 2 ビットを立てた値でストローブしても、ラッチは bit0 だけで決まる
    let s = mkState () |> withHyperShot
    Bus.setInput s 1 0b0000_1000uy // 2P に Start

    let s1 = Bus.write s 0x4016us 0x07uy // bit0=1（strobe）+ enable ビット両方 1
    let s2 = Bus.write s1 0x4016us 0x06uy // bit0=0（latch）+ enable ビット両方 1
    let _, p2 = readSerial s2 0x4017us

    p2 |> should equal [ 0uy; 0uy; 0uy; 1uy; 0uy; 0uy; 0uy; 0uy ]
