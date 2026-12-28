module FsNes.Core.Tests.Unit.Cpu.PageCrossCycleTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// $BD（LDA abs,X）だけで、またいだときに 1 サイクル足す共通の処理を見る。ほかの opcode が足す対象かどうかの表の値は、ここでは見ない
// $00FD に X=2 なら $00FF で同じページ、X=3 なら $0100 でまたぐ。またがない側も見るのは、いつも 1 足す実装を通さないため
// 出典: blargg cpu_timing_test6

/// LDA $00FD,X を 1 命令動かしたサイクル数
let private ldaAbsoluteXCycles (x: byte) : float =
    let start =
        { CpuState.initial with
            PC = 0x8000us
            X = x }

    let program = [| 0xBDuy; 0xFDuy; 0x00uy |]

    match TestHarness.step program start with
    | Ok cpu -> cpu.Cycles - start.Cycles
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``LDA abs,X は page cross しないとき BaseCycles だけ消費する`` () =
    ldaAbsoluteXCycles 2uy |> should equal 4.0

[<Fact>]
let ``LDA abs,X は page cross のとき cpu.Cycles に +1 が加算される`` () =
    ldaAbsoluteXCycles 3uy |> should equal 5.0

// 続けて 2 回呼んでも、前の回の状態が残らないことも見る
[<Fact>]
let ``page cross の有無で cpu.Cycles の差はちょうど 1`` () =
    ldaAbsoluteXCycles 3uy - ldaAbsoluteXCycles 2uy |> should equal 1.0
