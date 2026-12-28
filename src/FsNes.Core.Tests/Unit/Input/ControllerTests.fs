module FsNes.Core.Tests.Unit.Input.ControllerTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Input

// ストローブ 1→0 でラッチし、8 回読み出してビット列（bit0）を返すヘルパ
let private latchAndReadAll (buttons: byte) : byte list =
    let s0 = Controller.setButtons Controller.initial buttons
    let s1 = Controller.writeStrobe s0 1uy // strobe High
    let s2 = Controller.writeStrobe s1 0uy // strobe Low（ラッチ）

    let mutable s = s2

    [ for _ in 0..7 do
          let s', bit = Controller.read s
          s <- s'
          yield bit ]

[<Fact>]
let ``serial read は buttons を A B Select Start Up Down Left Right の順で返す`` () =
    // A(bit0)・Start(bit3)・Right(bit7) を押下
    let buttons = 0b1000_1001uy

    latchAndReadAll buttons
    |> should equal [ 1uy; 0uy; 0uy; 1uy; 0uy; 0uy; 0uy; 1uy ]

[<Fact>]
let ``9 回目以降の read は 1 を返す`` () =
    let s1 = Controller.writeStrobe Controller.initial 1uy
    let mutable s = Controller.writeStrobe s1 0uy

    for _ in 0..7 do
        let s', _ = Controller.read s
        s <- s'

    let _, bit9 = Controller.read s
    bit9 |> should equal 1uy

[<Fact>]
let ``strobe high は前進せず A を返し続ける`` () =
    // A(bit0) のみ押下。ストローブ High のままだと毎回 A を返しシフトは進まない
    let s0 = Controller.setButtons Controller.initial 0b0000_0001uy
    let s = Controller.writeStrobe s0 1uy // strobe High（維持）

    let _, b1 = Controller.read s
    let _, b2 = Controller.read s
    b1 |> should equal 1uy
    b2 |> should equal 1uy

[<Fact>]
let ``strobe high は A の bit のみ反映し他は反映しない`` () =
    // B(bit1) のみ押下。ストローブ High の読みは A(bit0)=0 を返す
    let s0 = Controller.setButtons Controller.initial 0b0000_0010uy
    let s = Controller.writeStrobe s0 1uy
    let _, bit = Controller.read s
    bit |> should equal 0uy
