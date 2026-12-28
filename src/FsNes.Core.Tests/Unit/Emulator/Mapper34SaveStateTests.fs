module FsNes.Core.Tests.Unit.Emulator.Mapper34SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

// PRG-RAM 8KB の中身は、マッパーの DTO でなくセーブの PrgRam に入る

[<Fact>]
let ``Nina001 の3 bank が save-state round-trip する`` () =
    let st =
        Nina001
            { Mapper34.initial with
                PrgBank = 1
                ChrBank0 = 3
                ChrBank1 = 7 }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Nina001 s ->
        s.PrgBank |> should equal 1
        s.ChrBank0 |> should equal 3
        s.ChrBank1 |> should equal 7
    | other -> failwithf "expected Nina001, got %A" other

[<Fact>]
let ``power-on（全 0）が round-trip で保たれる`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Nina001 Mapper34.initial)) with
    | Nina001 s ->
        s.PrgBank |> should equal 0
        s.ChrBank0 |> should equal 0
        s.ChrBank1 |> should equal 0
    | other -> failwithf "expected Nina001, got %A" other

[<Fact>]
let ``Nina001(34) は round-trip で別 case に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Nina001 { Mapper34.initial with PrgBank = 1 })) with
    | Nina001 _ -> ()
    | other -> failwithf "Nina001 が別 case に化けた: %A" other

[<Fact>]
let ``Nrom は Nina001(34) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto Nrom) with
    | Nrom -> ()
    | other -> failwithf "Nrom が別 case に化けた: %A" other

[<Fact>]
let ``BNROM のバンクが save-state を往復し、NINA-001 や UN1ROM に化けない`` () =
    let state = Bnrom { Mapper34.initial with PrgBank = 9 }

    SaveState.mapperFromDto (SaveState.mapperToDto state) |> should equal state
