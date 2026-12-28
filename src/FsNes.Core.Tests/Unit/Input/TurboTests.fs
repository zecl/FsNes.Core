module FsNes.Core.Tests.Unit.Input.TurboTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Input

// 連射。ゲームがコマごとにコントローラーのレジスタを読んだときの A の並びで見る

/// ストローブでラッチして、最初の 1 回（A）を読む
let private readA (buttons: byte) : int =
    let s = Controller.setButtons Controller.initial buttons
    let s = Controller.writeStrobe (Controller.writeStrobe s 1uy) 0uy
    let _, bit = Controller.read s
    int bit

/// n コマのあいだターボ A を押し続け、毎コマ読んだ A
let private holdTurboA (perSecond: int) (normal: byte) (n: int) : int list =
    let s = Turbo.create ()
    let half = Turbo.halfPeriod perSecond
    [ for _ in 1..n -> readA (Turbo.step s half true false normal) ]

[<Fact>]
let ``秒間 30 回は 押・離・押・離 で、押し始めのコマは押す`` () =
    holdTurboA 30 0uy 6 |> should equal [ 1; 0; 1; 0; 1; 0 ]

[<Fact>]
let ``秒間 15 回は 押・押・離・離`` () =
    holdTurboA 15 0uy 8 |> should equal [ 1; 1; 0; 0; 1; 1; 0; 0 ]

[<Fact>]
let ``通常の A とターボ A を同時に押すと、A は押しっぱなし`` () =
    holdTurboA 30 0b0000_0001uy 6 |> should equal [ 1; 1; 1; 1; 1; 1 ]

[<Fact>]
let ``離して押し直すと、また押すところから始まる`` () =
    let s = Turbo.create ()
    let half = Turbo.halfPeriod 15

    let at turbo =
        readA (Turbo.step s half turbo false 0uy)

    [ at true; at true; at true; at false; at true ]
    |> should equal [ 1; 1; 0; 0; 1 ]

[<Fact>]
let ``ターボ B は B だけを動かし、ほかのボタンはそのまま`` () =
    let s = Turbo.create ()
    let half = Turbo.halfPeriod 30
    let start = 0b0000_1000uy

    [ for _ in 1..4 -> Turbo.step s half false true start ]
    |> should equal [ 0b0000_1010uy; 0b0000_1000uy; 0b0000_1010uy; 0b0000_1000uy ]

[<Fact>]
let ``同じ入力の並びを 2 回流すと、ターボを含めて同じコマで同じ値になる`` () =
    let input =
        [ for f in 0..119 -> (f % 37 < 20), (f % 23 < 9), (if f % 5 = 0 then 0b0001_0000uy else 0uy) ]

    let run () =
        let s = Turbo.create ()
        let half = Turbo.halfPeriod 15
        [ for a, b, normal in input -> Turbo.step s half a b normal ]

    run () |> should equal (run ())
