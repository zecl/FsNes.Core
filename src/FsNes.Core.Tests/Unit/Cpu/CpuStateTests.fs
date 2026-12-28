module FsNes.Core.Tests.Unit.Cpu.CpuStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu

[<Fact>]
let ``CpuState.initial は SP = $FD を持つ`` () =
    CpuState.initial.SP |> should equal 0xFDuy

[<Fact>]
let ``CpuState.initial は I と U フラグがセットされている`` () =
    let p = CpuState.initial.P
    StatusFlags.isSet p StatusFlags.I |> should be True
    StatusFlags.isSet p StatusFlags.U |> should be True

[<Fact>]
let ``CpuState.initial は RESET に 7 サイクル消費する`` () =
    CpuState.initial.Cycles |> should equal 7.0

[<Fact>]
let ``clone は live と別名（mutate してもスナップショットは動かない）`` () =
    let live = CpuState.clone CpuState.initial
    let shot = CpuState.clone live
    live.A <- 0x42uy
    live.PC <- 0xC000us
    shot.A |> should equal 0uy
    shot.PC |> should equal 0us
    CpuState.initial.A |> should equal 0uy

[<Fact>]
let ``StatusFlags.setIf は条件が true のときフラグを設定する`` () =
    StatusFlags.setIf 0uy StatusFlags.Z true |> should equal StatusFlags.Z

[<Fact>]
let ``StatusFlags.setIf は条件が false のときフラグをクリアする`` () =
    StatusFlags.setIf StatusFlags.Z StatusFlags.Z false |> should equal 0uy

[<Fact>]
let ``StatusFlags.set と clear は逆の関係`` () =
    let p = StatusFlags.set 0uy StatusFlags.N
    StatusFlags.isSet p StatusFlags.N |> should be True
    let p' = StatusFlags.clear p StatusFlags.N
    StatusFlags.isSet p' StatusFlags.N |> should be False
