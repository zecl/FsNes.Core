module FsNes.Core.Tests.Unit.Input.InputMapperTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Input

// キーの型を選ばないことを見るため、キーは素の string にする
let private map =
    [ "X", NesButton.A
      "Z", NesButton.B
      "RShift", NesButton.Select
      "Enter", NesButton.Start
      "Up", NesButton.Up
      "Down", NesButton.Down
      "Left", NesButton.Left
      "Right", NesButton.Right ]

[<Fact>]
let ``NesButton.bit は A..Right を 0..7 に写す`` () =
    [ NesButton.A
      NesButton.B
      NesButton.Select
      NesButton.Start
      NesButton.Up
      NesButton.Down
      NesButton.Left
      NesButton.Right ]
    |> List.map NesButton.bit
    |> should equal [ 0; 1; 2; 3; 4; 5; 6; 7 ]

[<Fact>]
let ``readPolled は全キー押下で 0xFF を返す`` () =
    InputMapper.readPolled map (fun _ -> true) |> should equal 0xFFuy

[<Fact>]
let ``readPolled は単一キー押下で対応 bit のみ立てる`` () =
    // Select = bit2 = 0x04
    InputMapper.readPolled map (fun k -> k = "RShift") |> should equal 0x04uy

[<Fact>]
let ``readPolled は未マップキーを無視する`` () =
    InputMapper.readPolled map (fun k -> k = "Space") |> should equal 0x00uy

[<Fact>]
let ``bitOf はマップ済みキーの bit 位置を Some で返す`` () =
    InputMapper.bitOf map "Enter" |> should equal (Some 3)

[<Fact>]
let ``bitOf は未マップキーで None を返す`` () =
    InputMapper.bitOf map "Space" |> should equal (None: int option)

[<Fact>]
let ``route は操作している側にだけ入力を送り、もう一方は何も押していない`` () =
    InputMapper.route 0 0x81uy |> should equal (0x81uy, 0x00uy)
    InputMapper.route 1 0x81uy |> should equal (0x00uy, 0x81uy)

[<Fact>]
let ``switchPort は押し始めたコマだけ入れ替え、押し続けても 1 回`` () =
    let held = [ false; true; true; false; true; false ]

    held
    |> List.fold
        (fun (port, was, seen) h ->
            let p = InputMapper.switchPort port was h
            p, h, seen @ [ p ])
        (0, false, [])
    |> fun (_, _, seen) -> seen
    |> should equal [ 0; 1; 1; 1; 0; 0 ]
