module FsNes.Core.Tests.Unit.Emulator.Mapper72SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

// latch のフラグを落とすと、読み戻したあとの最初の write で誤って取り込む

[<Fact>]
let ``JF-17 の PRG/CHR バンクと latch フラグが save-state で round-trip する`` () =
    let st =
        JalecoJf17
            { PrgBank = 5
              ChrBank = 10
              PrgFlag = true
              ChrFlag = false }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | JalecoJf17 s ->
        s.PrgBank |> should equal 5
        s.ChrBank |> should equal 10
        s.PrgFlag |> should equal true
        s.ChrFlag |> should equal false
    | other -> failwithf "expected JalecoJf17, got %A" other

[<Fact>]
let ``power-on（全 0/false）が round-trip で保たれる`` () =
    let st = JalecoJf17 Mapper72.initial

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | JalecoJf17 s ->
        s.PrgBank |> should equal 0
        s.ChrBank |> should equal 0
        s.PrgFlag |> should equal false
        s.ChrFlag |> should equal false
    | other -> failwithf "expected JalecoJf17, got %A" other

[<Fact>]
let ``latch フラグの全組み合わせが round-trip する`` () =
    for pf in [ true; false ] do
        for cf in [ true; false ] do
            match
                SaveState.mapperFromDto (
                    SaveState.mapperToDto (
                        JalecoJf17
                            { PrgBank = 1
                              ChrBank = 2
                              PrgFlag = pf
                              ChrFlag = cf }
                    )
                )
            with
            | JalecoJf17 s ->
                s.PrgFlag |> should equal pf
                s.ChrFlag |> should equal cf
            | other -> failwithf "expected JalecoJf17, got %A" other

[<Fact>]
let ``JF-17(72) は DTO 共有相手の UxROM(2) に化けない`` () =
    match
        SaveState.mapperFromDto (
            SaveState.mapperToDto (
                JalecoJf17
                    { PrgBank = 4
                      ChrBank = 3
                      PrgFlag = true
                      ChrFlag = true }
            )
        )
    with
    | JalecoJf17 _ -> ()
    | other -> failwithf "JalecoJf17 が別 case に化けた: %A" other

[<Fact>]
let ``UxROM(2) は JF-17(72) に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { PrgBank = 4 })) with
    | Uxrom s -> s.PrgBank |> should equal 4
    | other -> failwithf "UxROM が別 case に化けた: %A" other
