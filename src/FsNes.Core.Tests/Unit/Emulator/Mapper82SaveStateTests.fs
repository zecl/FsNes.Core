module FsNes.Core.Tests.Unit.Emulator.Mapper82SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// work RAM の中身は、マッパーの DTO でなくセーブの PrgRam に入る

let private mkState () : Mapper82.State =
    { Chr = [| 0x10uy; 0x20uy; 100uy; 101uy; 102uy; 103uy |]
      ChrMode = 1
      Mirror = Vertical
      RamPerm = [| 0xCAuy; 0x69uy; 0x84uy |]
      Prg = [| 0x0Cuy; 0x10uy; 0x14uy |] }

[<Fact>]
let ``X1-017 の全レジスタが save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (TaitoX1017(mkState ()))) with
    | TaitoX1017 s ->
        s.Chr |> should equal [| 0x10uy; 0x20uy; 100uy; 101uy; 102uy; 103uy |]
        s.ChrMode |> should equal 1
        s.Mirror |> should equal Vertical
        s.Prg |> should equal [| 0x0Cuy; 0x10uy; 0x14uy |]
    | other -> failwithf "expected TaitoX1017, got %A" other

[<Fact>]
let ``work RAM の解錠状態が round-trip する`` () =
    // 落とすと、読み戻したあとにゲームのセーブデータが読めない
    match SaveState.mapperFromDto (SaveState.mapperToDto (TaitoX1017(mkState ()))) with
    | TaitoX1017 s ->
        s.RamPerm |> should equal [| 0xCAuy; 0x69uy; 0x84uy |]
        Mapper82.ramUnlocked s 0 |> should equal true
        Mapper82.ramUnlocked s 1 |> should equal true
        Mapper82.ramUnlocked s 2 |> should equal true
    | other -> failwithf "expected TaitoX1017, got %A" other

[<Fact>]
let ``施錠状態も正しく round-trip する（誤って解錠されない）`` () =
    let locked =
        TaitoX1017
            { mkState () with
                RamPerm = Array.zeroCreate 3 }

    match SaveState.mapperFromDto (SaveState.mapperToDto locked) with
    | TaitoX1017 s ->
        for r in 0..2 do
            Mapper82.ramUnlocked s r |> should equal false
    | other -> failwithf "expected TaitoX1017, got %A" other

[<Fact>]
let ``X1-017 は DTO 共有相手の X1-005(80) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (TaitoX1017(mkState ()))) with
    | TaitoX1017 _ -> ()
    | other -> failwithf "X1-017 が別 case に化けた: %A" other

[<Fact>]
let ``X1-005(80) は X1-017 に化けない（逆方向）`` () =
    let x1005 =
        TaitoX1005
            { Prg = [| 1uy; 2uy; 3uy |]
              Chr2K = [| 4uy; 5uy |]
              Chr1K = [| 6uy; 7uy; 8uy; 9uy |]
              Mirror = Vertical
              RamPermission = 0xA3uy }

    match SaveState.mapperFromDto (SaveState.mapperToDto x1005) with
    | TaitoX1005 s -> s.RamPermission |> should equal 0xA3uy
    | other -> failwithf "X1-005 が別 case に化けた: %A" other
