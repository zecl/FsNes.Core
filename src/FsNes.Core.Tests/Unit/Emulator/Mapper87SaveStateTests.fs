module FsNes.Core.Tests.Unit.Emulator.Mapper87SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

let private mkNonTrivial () = JalecoJfxx { ChrBank = 3 }

[<Fact>]
let ``JFxx の CHR バンクが save-state で round-trip する`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | JalecoJfxx s -> s.ChrBank |> should equal 3
    | other -> failwithf "expected JalecoJfxx, got %A" other

[<Fact>]
let ``JFxx は DTO 共有相手の CNROM(3) に化けない`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (mkNonTrivial ())) with
    | JalecoJfxx _ -> ()
    | other -> failwithf "JFxx が別 case に化けた: %A" other

[<Fact>]
let ``CNROM(3) は JFxx に化けない（逆方向）`` () =
    let cnrom = Cnrom { ChrBank = 2 }

    match SaveState.mapperFromDto (SaveState.mapperToDto cnrom) with
    | Cnrom s -> s.ChrBank |> should equal 2
    | other -> failwithf "CNROM が別 case に化けた: %A" other

[<Fact>]
let ``保持されるのは入替後のバンク番号（復元時に二重変換しない）`` () =
    // State は入れ替えたあとのバンク番号。復元で write を通すと二重に入れ替わる
    let s = Mapper87.write Mapper87.initial 0x01uy // 値1 → bank2
    s.ChrBank |> should equal 2

    match SaveState.mapperFromDto (SaveState.mapperToDto (JalecoJfxx s)) with
    | JalecoJfxx r -> r.ChrBank |> should equal 2
    | other -> failwithf "expected JalecoJfxx, got %A" other
