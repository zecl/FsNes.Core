module FsNes.Core.Tests.Unit.Emulator.Mapper184SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

let private mkNonTrivial () = Sunsoft1 { ChrLo = 3; ChrHi = 7 }

[<Fact>]
let ``Sunsoft-1 の CHR 2 窓が save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | Sunsoft1 s ->
        s.ChrLo |> should equal 3
        s.ChrHi |> should equal 7
    | other -> failwithf "expected Sunsoft1, got %A" other

[<Fact>]
let ``Sunsoft-1 は DTO 共有相手（GxROM / JF-13）に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | Sunsoft1 _ -> ()
    | other -> failwithf "Sunsoft-1 が別 case に化けた: %A" other

[<Fact>]
let ``GxROM(66) は Sunsoft-1 に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Gxrom { PrgBank = 1; ChrBank = 2 })) with
    | Gxrom s ->
        s.PrgBank |> should equal 1
        s.ChrBank |> should equal 2
    | other -> failwithf "GxROM が別 case に化けた: %A" other

[<Fact>]
let ``JF-13(86) は Sunsoft-1 に化けない（同フィールドを使う 3 つ目の case）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (JalecoJf13 { PrgBank = 2; ChrBank = 5 })) with
    | JalecoJf13 s ->
        s.PrgBank |> should equal 2
        s.ChrBank |> should equal 5
    | other -> failwithf "JF-13 が別 case に化けた: %A" other

[<Fact>]
let ``上位窓の 4-7 制約は復元後も保たれる`` () =
    // 復元で write を通すと二重に変換されるので、State をそのまま載せる
    let s = Mapper184.write Mapper184.initial 0x00uy
    s.ChrHi |> should equal 4

    match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft1 s)) with
    | Sunsoft1 r -> r.ChrHi |> should equal 4
    | other -> failwithf "expected Sunsoft1, got %A" other
