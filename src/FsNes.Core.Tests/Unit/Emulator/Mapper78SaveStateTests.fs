module FsNes.Core.Tests.Unit.Emulator.Mapper78SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

[<Fact>]
let ``JF-16 の PRG/CHR バンクと動的ミラーが save-state で round-trip する`` () =
    let st =
        JalecoJf16
            { PrgBank = 5
              ChrBank = 10
              Mirror = Vertical }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | JalecoJf16 s ->
        s.PrgBank |> should equal 5
        s.ChrBank |> should equal 10
        s.Mirror |> should equal Vertical
    | other -> failwithf "expected JalecoJf16, got %A" other

[<Fact>]
let ``power-on（PrgBank=0 / ChrBank=0 / ミラー=header）が round-trip で保たれる`` () =
    let st = JalecoJf16(Mapper78.initial Horizontal)

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | JalecoJf16 s ->
        s.PrgBank |> should equal 0
        s.ChrBank |> should equal 0
        s.Mirror |> should equal Horizontal
    | other -> failwithf "expected JalecoJf16, got %A" other

[<Fact>]
let ``H/V ミラー両方が round-trip する`` () =
    for m in [ Horizontal; Vertical ] do
        match SaveState.mapperFromDto (SaveState.mapperToDto (JalecoJf16 { PrgBank = 1; ChrBank = 2; Mirror = m })) with
        | JalecoJf16 s -> s.Mirror |> should equal m
        | other -> failwithf "expected JalecoJf16, got %A" other

[<Fact>]
let ``JF-16(78) は DTO 共有相手の UxROM(2) に化けない`` () =
    match
        SaveState.mapperFromDto (
            SaveState.mapperToDto (
                JalecoJf16
                    { PrgBank = 4
                      ChrBank = 3
                      Mirror = Vertical }
            )
        )
    with
    | JalecoJf16 _ -> ()
    | other -> failwithf "JalecoJf16 が別 case に化けた: %A" other

[<Fact>]
let ``UxROM(2) は JF-16(78) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { PrgBank = 4 })) with
    | Uxrom s -> s.PrgBank |> should equal 4
    | other -> failwithf "UxROM が別 case に化けた: %A" other
