module FsNes.Core.Tests.Unit.Emulator.Mapper93SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

[<Fact>]
let ``Sunsoft-2 の可変バンクと CHR enable が save-state で round-trip する`` () =
    let st = Sunsoft2 { PrgBank = 5; ChrEnabled = false }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Sunsoft2 s ->
        s.PrgBank |> should equal 5
        s.ChrEnabled |> should equal false
    | other -> failwithf "expected Sunsoft2, got %A" other

[<Fact>]
let ``power-on（PrgBank=0 / CHR enable）が round-trip で保たれる`` () =
    let st = Sunsoft2 Mapper93.initial

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Sunsoft2 s ->
        s.PrgBank |> should equal 0
        s.ChrEnabled |> should equal true
    | other -> failwithf "expected Sunsoft2, got %A" other

[<Fact>]
let ``CHR enable の両値が round-trip する`` () =
    for e in [ true; false ] do
        match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft2 { PrgBank = 3; ChrEnabled = e })) with
        | Sunsoft2 s -> s.ChrEnabled |> should equal e
        | other -> failwithf "expected Sunsoft2, got %A" other

[<Fact>]
let ``Sunsoft-2(93) は DTO 共有相手の UxROM(2) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft2 { PrgBank = 4; ChrEnabled = true })) with
    | Sunsoft2 _ -> ()
    | other -> failwithf "Sunsoft2 が別 case に化けた: %A" other

[<Fact>]
let ``UxROM(2) は Sunsoft-2(93) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { PrgBank = 4 })) with
    | Uxrom s -> s.PrgBank |> should equal 4
    | other -> failwithf "UxROM が別 case に化けた: %A" other
