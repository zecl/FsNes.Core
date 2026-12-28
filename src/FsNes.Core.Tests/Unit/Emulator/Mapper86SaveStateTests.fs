module FsNes.Core.Tests.Unit.Emulator.Mapper86SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

let private mkNonTrivial () = JalecoJf13 { PrgBank = 3; ChrBank = 7 }

[<Fact>]
let ``JF-13 banking(PrgBank/ChrBank)が save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | JalecoJf13 s ->
        s.PrgBank |> should equal 3
        s.ChrBank |> should equal 7
    | other -> failwithf "expected JalecoJf13, got %A" other

[<Fact>]
let ``JF-13 は DTO 共有相手の GxROM(66) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | JalecoJf13 _ -> ()
    | other -> failwithf "JF-13 が別 case に化けた: %A" other

[<Fact>]
let ``GxROM(66) は JF-13 に化けない（逆方向）`` () =
    let gxrom = Gxrom { PrgBank = 1; ChrBank = 2 }

    match SaveState.mapperFromDto (SaveState.mapperToDto gxrom) with
    | Gxrom s ->
        s.PrgBank |> should equal 1
        s.ChrBank |> should equal 2
    | other -> failwithf "GxROM が別 case に化けた: %A" other
