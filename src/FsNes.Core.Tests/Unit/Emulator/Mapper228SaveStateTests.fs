module FsNes.Core.Tests.Unit.Emulator.Mapper228SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// 借りる欄: UxromPrgBank=Page、Mmc2PrgBank=Chip、CnromChrBank=Chr、IremMirrorInt=Mirror

[<Fact>]
let ``Action52 の PRG/CHR/Mirror が save-state round-trip する`` () =
    let src: Mapper228.State =
        { Chip = 3
          Page = 17
          SameBank = true
          ChrBank = 43
          Mirror = Horizontal }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Action52 src)) with
    | Action52 s ->
        s |> should equal src
        s.Mirror |> should equal Horizontal
    | other -> failwithf "expected Action52, got %A" other

[<Fact>]
let ``power-on initial が round-trip で保たれる`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Action52 Mapper228.initial)) with
    | Action52 s -> s |> should equal Mapper228.initial
    | other -> failwithf "expected Action52, got %A" other

[<Fact>]
let ``Action52(228) は Bf9096(232) に化けない`` () =
    match
        SaveState.mapperFromDto (
            SaveState.mapperToDto (
                Action52
                    { Chip = 1
                      Page = 10
                      SameBank = false
                      ChrBank = 1
                      Mirror = Vertical }
            )
        )
    with
    | Action52 _ -> ()
    | other -> failwithf "Action52 が別 case に化けた: %A" other

[<Fact>]
let ``Bf9096(232) は Action52(228) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Bf9096 { Block = 2; Page = 1 })) with
    | Bf9096 s ->
        s.Block |> should equal 2
        s.Page |> should equal 1
    | other -> failwithf "Bf9096 が別 case に化けた: %A" other

[<Fact>]
let ``KindAction52 は 46`` () =
    SaveStateDto.KindAction52 |> should equal 46
