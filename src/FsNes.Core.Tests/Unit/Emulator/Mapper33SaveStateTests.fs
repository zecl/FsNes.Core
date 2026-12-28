module FsNes.Core.Tests.Unit.Emulator.Mapper33SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator
open FsNes.Core.Ppu

/// 全部の欄を初めの値から動かした TC0190
let private mkNonTrivial () =
    TaitoTc0190
        { Prg = [| 0x11uy; 0x22uy |]
          Chr2K = [| 0x33uy; 0x44uy |]
          Chr1K = [| 0x55uy; 0x66uy; 0x77uy; 0x88uy |]
          Mirror = Horizontal }

[<Fact>]
let ``TC0190 banking(Prg/Chr2K/Chr1K/Mirror)が save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | TaitoTc0190 s ->
        s.Prg |> should equal [| 0x11uy; 0x22uy |]
        s.Chr2K |> should equal [| 0x33uy; 0x44uy |]
        s.Chr1K |> should equal [| 0x55uy; 0x66uy; 0x77uy; 0x88uy |]
        s.Mirror |> should equal Horizontal
    | other -> failwithf "expected TaitoTc0190, got %A" other

[<Fact>]
let ``TC0190 は DTO 共有相手の Taito X1-005(80) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | TaitoTc0190 _ -> ()
    | other -> failwithf "TC0190 が別 case に化けた: %A" other

[<Fact>]
let ``Taito X1-005(80) は TC0190 に化けない（逆方向）`` () =
    let x1005 = TaitoX1005(Mapper80.initial Vertical)

    match SaveState.mapperFromDto (SaveState.mapperToDto x1005) with
    | TaitoX1005 _ -> ()
    | other -> failwithf "X1-005 が別 case に化けた: %A" other

[<Fact>]
let ``TC0190 の配列は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr1k = [| 0uy; 1uy; 2uy; 3uy |]

    let state =
        TaitoTc0190
            { Prg = [| 0uy; 0uy |]
              Chr2K = [| 0uy; 0uy |]
              Chr1K = chr1k
              Mirror = Vertical }

    let dto = SaveState.mapperToDto state
    chr1k.[2] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | TaitoTc0190 s -> s.Chr1K.[2] |> should equal 2uy
    | other -> failwithf "expected TaitoTc0190, got %A" other
