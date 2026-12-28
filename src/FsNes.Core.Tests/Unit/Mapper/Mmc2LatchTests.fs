module FsNes.Core.Tests.Unit.Mapper.Mmc2LatchTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

[<Fact>]
let ``latchEvent: 4 トリガ範囲が正しい窓/ラッチへ`` () =
    Mmc2Latch.latchEvent 0x0FD8us |> should equal (Some(0, Mmc2Latch.FD))
    Mmc2Latch.latchEvent 0x0FDFus |> should equal (Some(0, Mmc2Latch.FD))
    Mmc2Latch.latchEvent 0x0FE8us |> should equal (Some(0, Mmc2Latch.FE))
    Mmc2Latch.latchEvent 0x0FEFus |> should equal (Some(0, Mmc2Latch.FE))
    Mmc2Latch.latchEvent 0x1FD8us |> should equal (Some(1, Mmc2Latch.FD))
    Mmc2Latch.latchEvent 0x1FE8us |> should equal (Some(1, Mmc2Latch.FE))

[<Fact>]
let ``latchEvent: 範囲外は None（境界の1つ外）`` () =
    Mmc2Latch.latchEvent 0x0FD7us |> should equal None // FD 範囲の直前
    Mmc2Latch.latchEvent 0x0FE0us |> should equal None // FD 範囲の直後・FE の直前
    Mmc2Latch.latchEvent 0x0FF0us |> should equal None // FE 範囲の直後
    Mmc2Latch.latchEvent 0x0000us |> should equal None
    Mmc2Latch.latchEvent 0x1FFFus |> should equal None

[<Fact>]
let ``applyFetch: 窓0のフェッチは Latch0 のみ更新（前後半独立）`` () =
    let s = Mmc2Latch.applyFetch Mmc2Latch.initial 0x0FE8us
    s.Latch0 |> should equal Mmc2Latch.FE
    s.Latch1 |> should equal Mmc2Latch.FD // 窓1 は不変

[<Fact>]
let ``applyFetch: 窓1のフェッチは Latch1 のみ更新`` () =
    let s = Mmc2Latch.applyFetch Mmc2Latch.initial 0x1FE8us
    s.Latch1 |> should equal Mmc2Latch.FE
    s.Latch0 |> should equal Mmc2Latch.FD

[<Fact>]
let ``applyFetch: トリガ外は状態不変`` () =
    Mmc2Latch.applyFetch Mmc2Latch.initial 0x0000us
    |> should equal Mmc2Latch.initial

[<Fact>]
let ``applyFetch: FD→FE→FD の連続遷移`` () =
    let s0 = Mmc2Latch.initial // Latch0=FD
    let s1 = Mmc2Latch.applyFetch s0 0x0FE8us // →FE
    s1.Latch0 |> should equal Mmc2Latch.FE
    let s2 = Mmc2Latch.applyFetch s1 0x0FD8us // →FD
    s2.Latch0 |> should equal Mmc2Latch.FD

[<Fact>]
let ``write: 各レジスタが対応バンクを設定（下位5bitマスク）`` () =
    let s =
        Mmc2Latch.initial
        |> fun st -> Mmc2Latch.write st 0xB123us 0x05uy // Bank0FD
        |> fun st -> Mmc2Latch.write st 0xC456us 0x0Auy // Bank0FE
        |> fun st -> Mmc2Latch.write st 0xD789us 0x11uy // Bank1FD
        |> fun st -> Mmc2Latch.write st 0xEABCus 0x1Fuy // Bank1FE

    s.Bank0FD |> should equal 5
    s.Bank0FE |> should equal 0x0A
    s.Bank1FD |> should equal 0x11
    s.Bank1FE |> should equal 0x1F

[<Fact>]
let ``write: 値は下位5bitにマスク`` () =
    let s = Mmc2Latch.write Mmc2Latch.initial 0xB000us 0xE5uy // 0xE5 & 0x1F = 0x05
    s.Bank0FD |> should equal 0x05

[<Fact>]
let ``currentBanks: 現ラッチが FD/FE レジスタを選ぶ`` () =
    let s =
        { Mmc2Latch.initial with
            Bank0FD = 1
            Bank0FE = 7
            Bank1FD = 2
            Bank1FE = 9
            Latch0 = Mmc2Latch.FE
            Latch1 = Mmc2Latch.FD }

    // struct タプルは should equal (a, b) だと期待値側の型が合わないので、分けて比べる
    let struct (b0, b1) = Mmc2Latch.currentBanks s
    b0 |> should equal 7 // 窓0=FE(7)
    b1 |> should equal 2 // 窓1=FD(2)

[<Fact>]
let ``chrBankOffsets: 4KB×2 を 1KB×8 に展開`` () =
    let s =
        { Mmc2Latch.initial with
            Bank0FD = 3
            Bank1FD = 5 }

    let offs = Mmc2Latch.chrBankOffsets s (128 * 1024)
    offs.[0] |> should equal (3 * 0x1000) // 窓0 先頭
    offs.[3] |> should equal (3 * 0x1000 + 3 * 0x400)
    offs.[4] |> should equal (5 * 0x1000) // 窓1 先頭
    offs.[7] |> should equal (5 * 0x1000 + 3 * 0x400)

[<Fact>]
let ``chrBankOffsets: 過大バンクは %正規化`` () =
    let s = { Mmc2Latch.initial with Bank0FD = 40 } // 32 バンクで 40%32=8
    let a = Mmc2Latch.chrBankOffsets s (128 * 1024)
    let b = Mmc2Latch.chrBankOffsets { Mmc2Latch.initial with Bank0FD = 8 } (128 * 1024)
    a |> should equal b

[<Fact>]
let ``統合: フェッチで窓0が FE バンクへ切替わる`` () =
    let s =
        { Mmc2Latch.initial with
            Bank0FD = 1
            Bank0FE = 6 }

    (Mmc2Latch.chrBankOffsets s (128 * 1024)).[0] |> should equal (1 * 0x1000)
    let s' = Mmc2Latch.applyFetch s 0x0FE8us
    (Mmc2Latch.chrBankOffsets s' (128 * 1024)).[0] |> should equal (6 * 0x1000)

[<Fact>]
let ``決定的（同入力→同出力）`` () =
    let s = Mmc2Latch.applyFetch Mmc2Latch.initial 0x1FD8us

    Mmc2Latch.chrBankOffsets s (64 * 1024)
    |> should equal (Mmc2Latch.chrBankOffsets s (64 * 1024))
