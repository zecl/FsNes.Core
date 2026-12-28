module FsNes.Core.Tests.Unit.Emulator.Mapper70SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

[<Fact>]
let ``banking が save-state で round-trip する`` () =
    let st =
        Bandai74161
            { PrgBank = 3
              ChrBank = 9
              ScreenB = false
              Variant = Mapper70.Hardwired }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Bandai74161 s ->
        s.PrgBank |> should equal 3
        s.ChrBank |> should equal 9
    | other -> failwithf "expected Bandai74161, got %A" other

[<Fact>]
let ``152 の 1 画面ミラー選択(ScreenB)が round-trip する`` () =
    let st =
        Bandai74161
            { PrgBank = 0
              ChrBank = 0
              ScreenB = true
              Variant = Mapper70.MirrorControl }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Bandai74161 s -> s.ScreenB |> should equal true
    | other -> failwithf "expected Bandai74161, got %A" other

[<Fact>]
let ``Bandai74161 は DTO 共有相手の GxROM(66) に化けない`` () =
    let st =
        Bandai74161
            { PrgBank = 1
              ChrBank = 2
              ScreenB = false
              Variant = Mapper70.Hardwired }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | Bandai74161 _ -> ()
    | other -> failwithf "別 case に化けた: %A" other

[<Fact>]
let ``GxROM(66) は Bandai74161 に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Gxrom { PrgBank = 1; ChrBank = 2 })) with
    | Gxrom s ->
        s.PrgBank |> should equal 1
        s.ChrBank |> should equal 2
    | other -> failwithf "GxROM が別 case に化けた: %A" other

[<Fact>]
let ``JF-13(86) は Bandai74161 に化けない（同フィールドを使う 3 つ目の case）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (JalecoJf13 { PrgBank = 2; ChrBank = 5 })) with
    | JalecoJf13 s ->
        s.PrgBank |> should equal 2
        s.ChrBank |> should equal 5
    | other -> failwithf "JF-13 が別 case に化けた: %A" other
