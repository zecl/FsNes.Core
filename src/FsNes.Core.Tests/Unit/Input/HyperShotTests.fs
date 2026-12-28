module FsNes.Core.Tests.Unit.Input.HyperShotTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Input

// コナミ ハイパーショット。ビットの並びの出典は NESdev で、Hyper Olympic (Japan) の読み方とも合う。
// このゲームは enable のビットに両方 0 を書くので、enable の P1 と P2 の区別は実 ROM では確かめられない

let private attached = HyperShot.attached

[<Fact>]
let ``enable は bit1 が P1、bit2 が P2`` () =
    // $4016 に 0xFD（bit1=0 / bit2=1）＝ P1 だけ有効。
    let s =
        attached
        |> HyperShot.setInput 0 true true
        |> HyperShot.setInput 1 true true
        |> HyperShot.writeEnable 0xFDuy

    s.EnableP1 |> should equal true
    s.EnableP2 |> should equal false
    // P1 のビット（bit1|bit2）だけが立ち、P2（bit3|bit4）は 0。
    HyperShot.readBits s |> should equal 0x06uy

    // 0xFB（bit1=1 / bit2=0）＝ P2 だけ有効。
    let s2 =
        attached
        |> HyperShot.setInput 0 true true
        |> HyperShot.setInput 1 true true
        |> HyperShot.writeEnable 0xFBuy

    s2.EnableP1 |> should equal false
    s2.EnableP2 |> should equal true
    HyperShot.readBits s2 |> should equal 0x18uy

[<Fact>]
let ``Run は bit1、Jump は bit2`` () =
    let run =
        attached |> HyperShot.setInput 0 true false |> HyperShot.writeEnable 0x00uy

    HyperShot.readBits run |> should equal 0x02uy

    let jump =
        attached |> HyperShot.setInput 0 false true |> HyperShot.writeEnable 0x00uy

    HyperShot.readBits jump |> should equal 0x04uy

    // 2P も同じ並び（bit3=Run / bit4=Jump）。
    let run2 =
        attached |> HyperShot.setInput 1 true false |> HyperShot.writeEnable 0x00uy

    HyperShot.readBits run2 |> should equal 0x08uy

    let jump2 =
        attached |> HyperShot.setInput 1 false true |> HyperShot.writeEnable 0x00uy

    HyperShot.readBits jump2 |> should equal 0x10uy

[<Fact>]
let ``enable は active low（ビットが 0 のとき有効）`` () =
    let allPressed =
        attached |> HyperShot.setInput 0 true true |> HyperShot.setInput 1 true true

    // 0x00 は両方 0 で、両方有効。Hyper Olympic が書く値
    let both = allPressed |> HyperShot.writeEnable 0x00uy
    both.EnableP1 |> should equal true
    both.EnableP2 |> should equal true
    HyperShot.readBits both |> should equal 0x1Euy // bit1|bit2|bit3|bit4

    // 0x06 ＝ 両方 1 ＝ 両方無効。
    let neither = allPressed |> HyperShot.writeEnable 0x06uy
    neither.EnableP1 |> should equal false
    neither.EnableP2 |> should equal false
    HyperShot.readBits neither |> should equal 0uy

[<Fact>]
let ``enable されていないプレイヤーの Run/Jump は常に 0`` () =
    // 出典: NESdev。$4016 の enable のビットが 1 のプレイヤーは、Run も Jump も 0
    let s =
        attached
        |> HyperShot.setInput 0 true true // 1P は両ボタン押下
        |> HyperShot.setInput 1 true true // 2P も両ボタン押下
        |> HyperShot.writeEnable 0x06uy // 両方 disable

    HyperShot.readBits s |> should equal 0uy

[<Fact>]
let ``$4016 の bit0（ストローブ）は enable 解釈に影響しない`` () =
    let withStrobe =
        attached |> HyperShot.setInput 0 true true |> HyperShot.writeEnable 0x01uy

    let withoutStrobe =
        attached |> HyperShot.setInput 0 true true |> HyperShot.writeEnable 0x00uy

    withStrobe.EnableP1 |> should equal withoutStrobe.EnableP1
    withStrobe.EnableP2 |> should equal withoutStrobe.EnableP2
    HyperShot.readBits withStrobe |> should equal (HyperShot.readBits withoutStrobe)

[<Fact>]
let ``未接続（非対応 ROM）では 1bit も出さない`` () =
    // HyperShot.initial は Attached=false
    let s =
        HyperShot.initial
        |> HyperShot.setInput 0 true true
        |> HyperShot.setInput 1 true true
        |> HyperShot.writeEnable 0x00uy

    HyperShot.readBits s |> should equal 0uy

[<Fact>]
let ``範囲外の player は静かに無視せず例外にする`` () =
    // Bus.setInput は範囲外を黙って無視する。こちらはわざと例外にする
    (fun () -> HyperShot.setInput 2 true true attached |> ignore)
    |> should throw typeof<System.ArgumentException>

    (fun () -> HyperShot.setInput -1 true true attached |> ignore)
    |> should throw typeof<System.ArgumentException>

[<Fact>]
let ``setInput は他方のプレイヤーを触らない`` () =
    let s =
        attached |> HyperShot.setInput 0 true false |> HyperShot.setInput 1 false true

    s.P1Run |> should equal true
    s.P1Jump |> should equal false
    s.P2Run |> should equal false
    s.P2Jump |> should equal true
