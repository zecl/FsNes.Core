module FsNes.Core.Tests.Unit.Emulator.Mapper88SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

let private mkState () =
    Namco118
        { BankSelect = 6uy
          Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |] }

[<Fact>]
let ``Namco118 の banking が save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkState ())) with
    | Namco118 s ->
        s.BankSelect |> should equal 6uy
        s.Banks |> should equal [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
    | other -> failwithf "expected Namco118, got %A" other

[<Fact>]
let ``power-on（全 0 banking）が round-trip で保たれる`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Namco118 Mapper206.initial)) with
    | Namco118 s ->
        s.BankSelect |> should equal 0uy
        s.Banks |> should equal (Array.zeroCreate<byte> 8)
    | other -> failwithf "expected Namco118, got %A" other

[<Fact>]
let ``Namco118(88) は DTO 共有相手の Namcot108(206) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkState ())) with
    | Namco118 _ -> ()
    | other -> failwithf "Namco118 が別 case に化けた: %A" other

[<Fact>]
let ``Namcot108(206) は Namco118(88) に化けない（逆方向）`` () =
    let st =
        Namcot108
            { BankSelect = 3uy
              Banks = Array.init 8 byte }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Namcot108 s -> s.BankSelect |> should equal 3uy
    | other -> failwithf "Namcot108 が別 case に化けた: %A" other

[<Fact>]
let ``Namcot3425(95) は Namco118(88) に化けない（同じ DTO フィールドを使う）`` () =
    let st =
        Namcot3425
            { BankSelect = 5uy
              Banks = Array.init 8 byte }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Namcot3425 _ -> ()
    | other -> failwithf "Namcot3425 が別 case に化けた: %A" other
