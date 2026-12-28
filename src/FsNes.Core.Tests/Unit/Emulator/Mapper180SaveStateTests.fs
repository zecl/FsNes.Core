module FsNes.Core.Tests.Unit.Emulator.Mapper180SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

[<Fact>]
let ``UNROM reverse の可変バンクが save-state で round-trip する`` () =
    let st = Uxrom180 { PrgBank = 5 }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Uxrom180 s -> s.PrgBank |> should equal 5
    | other -> failwithf "expected Uxrom180, got %A" other

[<Fact>]
let ``power-on の可変バンク 0 が round-trip で保たれる`` () =
    let st = Uxrom180 Mapper180.initial

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Uxrom180 s -> s.PrgBank |> should equal 0
    | other -> failwithf "expected Uxrom180, got %A" other

[<Fact>]
let ``UNROM reverse(180) は DTO 共有相手の UxROM(2) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom180 { PrgBank = 4 })) with
    | Uxrom180 _ -> ()
    | other -> failwithf "Uxrom180 が別 case に化けた: %A" other

[<Fact>]
let ``UxROM(2) は UNROM reverse(180) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { PrgBank = 4 })) with
    | Uxrom s -> s.PrgBank |> should equal 4
    | other -> failwithf "UxROM が別 case に化けた: %A" other
