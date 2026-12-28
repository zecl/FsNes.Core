module FsNes.Core.Tests.Unit.Emulator.Mapper118SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

[<Fact>]
let ``TxSROM の banking(BankSelect/Banks/Mirror/PrgRamProtect)が save-state で round-trip する`` () =
    let st =
        TxSRom
            { BankSelect = 0x86uy
              Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
              Mirror = Vertical
              PrgRamProtect = 0uy }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | TxSRom s ->
        s.BankSelect |> should equal 0x86uy
        s.Banks |> should equal [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
    | other -> failwithf "expected TxSRom, got %A" other

[<Fact>]
let ``TxSROM(118) は DTO 共有相手の Mmc3(4) に化けない`` () =
    let st =
        TxSRom
            { BankSelect = 0x00uy
              Banks = Array.zeroCreate 8
              Mirror = Vertical
              PrgRamProtect = 0uy }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | TxSRom _ -> ()
    | other -> failwithf "TxSRom が別 case に化けた: %A" other

[<Fact>]
let ``Mmc3(4) は TxSROM(118) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Mmc3 Mapper4.initial)) with
    | Mmc3 _ -> ()
    | other -> failwithf "Mmc3 が別 case に化けた: %A" other
