module FsNes.Core.Tests.Unit.Emulator.Mapper232SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

[<Fact>]
let ``Bf9096 の block/page が save-state round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Bf9096 { Block = 3; Page = 2 })) with
    | Bf9096 s ->
        s.Block |> should equal 3
        s.Page |> should equal 2
    | other -> failwithf "expected Bf9096, got %A" other

[<Fact>]
let ``power-on（block0/page0）が round-trip で保たれる`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Bf9096 Mapper232.initial)) with
    | Bf9096 s ->
        s.Block |> should equal 0
        s.Page |> should equal 0
    | other -> failwithf "expected Bf9096, got %A" other

[<Fact>]
let ``Bf9096(232) は Camerica(71) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Bf9096 { Block = 1; Page = 1 })) with
    | Bf9096 _ -> ()
    | other -> failwithf "Bf9096 が別 case に化けた: %A" other

[<Fact>]
let ``Camerica(71) は Bf9096(232) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Camerica { PrgBank = 5 })) with
    | Camerica s -> s.PrgBank |> should equal 5
    | other -> failwithf "Camerica が別 case に化けた: %A" other
