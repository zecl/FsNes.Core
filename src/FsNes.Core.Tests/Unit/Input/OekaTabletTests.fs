module FsNes.Core.Tests.Unit.Input.OekaTabletTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Input

// おえかキッズのタブレット（mapper 96）。仕様: https://www.nesdev.org/wiki/Oeka_Kids_tablet
// 18 bit を上の桁から X 8 bit・Y 8 bit・触れている・押している の順に、反転して $4017 の bit3 に出す。
// X は 0〜239、Y は 0〜255 に縮めて送る（ゲームが X × 256/240、Y × 240/256 で戻す）。
// bit2 は wiki の読み方の手順（advance を立てたら 0 を待ち、下ろしたら 1 を待つ）に合わせる。

let private readAll (s: OekaTabletState) : int =
    let mutable st = s
    let write b = st <- OekaTablet.writeControl b st
    let read () = OekaTablet.readBits st
    write 0uy
    write 1uy
    read () &&& 0x04uy |> should equal 0x04uy
    let mutable v = 0

    for _ in 1 .. OekaTablet.ReportBits do
        write 3uy
        let r = read ()
        r &&& 0x04uy |> should equal 0uy
        v <- (v <<< 1) ||| (if r &&& 0x08uy = 0uy then 1 else 0)
        write 1uy
        read () &&& 0x04uy |> should equal 0x04uy

    v

[<Fact>]
let ``X は 0〜239、Y は 0〜255 に縮めて送る`` () =
    OekaTablet.tabletX 0 |> should equal 0
    OekaTablet.tabletX 255 |> should equal 239
    OekaTablet.tabletY 0 |> should equal 0
    OekaTablet.tabletY 239 |> should equal 254
    OekaTablet.tabletX 128 |> should equal 120
    OekaTablet.tabletY 120 |> should equal 128

[<Fact>]
let ``ゲームが X × 256/240、Y × 240/256 で戻すと、もとの画面の座標から 1 以内に戻る`` () =
    for x in 0..255 do
        let back = OekaTablet.tabletX x * 256 / 240
        abs (back - x) |> should be (lessThanOrEqualTo 1)

    for y in 0..239 do
        let back = OekaTablet.tabletY y * 240 / 256
        abs (back - y) |> should be (lessThanOrEqualTo 1)

[<Fact>]
let ``18 bit を上の桁から、X・Y・触れている・押している の順に返す`` () =
    let v = readAll (OekaTablet.attached |> OekaTablet.setInput 128 120 true false)

    v >>> 10 |> should equal 120
    (v >>> 2) &&& 0xFF |> should equal 128
    v &&& 0x03 |> should equal 0x02

[<Fact>]
let ``押しているだけのときは最後の bit が立つ`` () =
    let v = readAll (OekaTablet.attached |> OekaTablet.setInput 0 100 false true)
    v &&& 0x03 |> should equal 0x01

[<Fact>]
let ``データは反転して出す（全部 0 の報告は bit3 が全部 1）`` () =
    let mutable st = OekaTablet.attached |> OekaTablet.setInput 0 0 false false

    st <- OekaTablet.writeControl 0uy st
    st <- OekaTablet.writeControl 1uy st

    for _ in 1 .. OekaTablet.ReportBits do
        st <- OekaTablet.writeControl 3uy st
        OekaTablet.readBits st &&& 0x08uy |> should equal 0x08uy
        st <- OekaTablet.writeControl 1uy st

[<Fact>]
let ``進むのは strobe が 1 のまま advance が 0 から 1 になったときだけ`` () =
    let s = OekaTablet.attached |> OekaTablet.setInput 137 100 false false
    let s = s |> OekaTablet.writeControl 0uy |> OekaTablet.writeControl 1uy
    let s = OekaTablet.writeControl 3uy s
    s.BitsSent |> should equal 1
    let s = OekaTablet.writeControl 3uy s
    s.BitsSent |> should equal 1
    let s = s |> OekaTablet.writeControl 1uy |> OekaTablet.writeControl 3uy
    s.BitsSent |> should equal 2

[<Fact>]
let ``strobe が 0 のあいだは bit2 も bit3 も 0`` () =
    let s =
        OekaTablet.attached
        |> OekaTablet.setInput 10 10 true true
        |> OekaTablet.writeControl 0uy

    OekaTablet.readBits s |> should equal 0uy

[<Fact>]
let ``strobe を 0 にすると今の入力を取り込み直し、最初の bit からやり直す`` () =
    let s = OekaTablet.attached |> OekaTablet.setInput 255 0 false false
    let s = s |> OekaTablet.writeControl 0uy |> OekaTablet.writeControl 1uy
    let s = OekaTablet.writeControl 3uy s
    let s = OekaTablet.setInput 0 0 false false s
    let s = s |> OekaTablet.writeControl 0uy
    s.BitsSent |> should equal 0
    s.Report |> should equal 0

[<Fact>]
let ``座標は画面の範囲へ丸める`` () =
    let s = OekaTablet.attached |> OekaTablet.setInput 999 -5 false false
    s.X |> should equal 255
    s.Y |> should equal 0

[<Fact>]
let ``刺さっていなければ $4017 に何も載せない`` () =
    let s =
        OekaTablet.initial
        |> OekaTablet.setInput 120 200 true true
        |> OekaTablet.writeControl 1uy

    OekaTablet.readBits s |> should equal 0uy
