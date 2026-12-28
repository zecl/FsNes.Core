module FsNes.Core.Tests.Unit.Emulator.Mapper13SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

// CHR-RAM 16KB の中身は、マッパーの DTO でなく PpuDto.ChrRam に入る

[<Fact>]
let ``Cprom の ChrBank が全 4 値で save-state round-trip する`` () =
    for bank in 0..3 do
        match SaveState.mapperFromDto (SaveState.mapperToDto (Cprom { ChrBank = bank })) with
        | Cprom s -> s.ChrBank |> should equal bank
        | other -> failwithf "expected Cprom, got %A" other

[<Fact>]
let ``power-on（ChrBank=0）が round-trip で保たれる`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Cprom Mapper13.initial)) with
    | Cprom s -> s.ChrBank |> should equal 0
    | other -> failwithf "expected Cprom, got %A" other

[<Fact>]
let ``Cprom(13) は DTO 借用相手の CNROM(3) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Cprom { ChrBank = 2 })) with
    | Cprom _ -> ()
    | other -> failwithf "Cprom が別 case に化けた: %A" other

[<Fact>]
let ``CNROM(3) は Cprom(13) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Cnrom { ChrBank = 5 })) with
    | Cnrom s -> s.ChrBank |> should equal 5
    | other -> failwithf "CNROM が別 case に化けた: %A" other
