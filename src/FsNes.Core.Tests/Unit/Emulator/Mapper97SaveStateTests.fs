module FsNes.Core.Tests.Unit.Emulator.Mapper97SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

[<Fact>]
let ``TAM-S1 の可変バンクとミラーが save-state で round-trip する`` () =
    let st = IremTamS1 { PrgBank = 9; Mirror = Vertical }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | IremTamS1 s ->
        s.PrgBank |> should equal 9
        s.Mirror |> should equal Vertical
    | other -> failwithf "expected IremTamS1, got %A" other

[<Fact>]
let ``power-on の -1（最終バンク固定）が round-trip で保たれる`` () =
    // byte の欄に載せると -1 が 255 に化けるので、int の欄を使う
    let st = IremTamS1(Mapper97.initial Horizontal)

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | IremTamS1 s ->
        s.PrgBank |> should equal -1
        s.Mirror |> should equal Horizontal
    | other -> failwithf "expected IremTamS1, got %A" other

[<Fact>]
let ``4 値ミラーがすべて round-trip する`` () =
    for m in [ Horizontal; Vertical; SingleScreenLower; SingleScreenUpper ] do
        match SaveState.mapperFromDto (SaveState.mapperToDto (IremTamS1 { PrgBank = 3; Mirror = m })) with
        | IremTamS1 s -> s.Mirror |> should equal m
        | other -> failwithf "expected IremTamS1, got %A" other

[<Fact>]
let ``TAM-S1 は DTO 共有相手の UxROM(2) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (IremTamS1 { PrgBank = 4; Mirror = Vertical })) with
    | IremTamS1 _ -> ()
    | other -> failwithf "TAM-S1 が別 case に化けた: %A" other

[<Fact>]
let ``UxROM(2) は TAM-S1 に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { PrgBank = 4 })) with
    | Uxrom s -> s.PrgBank |> should equal 4
    | other -> failwithf "UxROM が別 case に化けた: %A" other
