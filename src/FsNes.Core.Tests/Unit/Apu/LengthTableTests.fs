module FsNes.Core.Tests.Unit.Apu.LengthTableTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// 出典: https://www.nesdev.org/wiki/APU_Length_Counter

[<Fact>]
let ``length table は 32 エントリを持つ`` () =
    LengthCounter.table.Length |> should equal 32

[<Fact>]
let ``length table は NESdev のリファレンス値と一致する`` () =
    let expected =
        [| 10uy
           254uy
           20uy
           2uy
           40uy
           4uy
           80uy
           6uy
           160uy
           8uy
           60uy
           10uy
           14uy
           12uy
           26uy
           14uy
           12uy
           16uy
           24uy
           18uy
           48uy
           20uy
           96uy
           22uy
           192uy
           24uy
           72uy
           26uy
           16uy
           28uy
           32uy
           30uy |]

    LengthCounter.table |> should equal expected

[<Fact>]
let ``lookup は index を下位 5 bit にマスクする`` () =
    LengthCounter.lookup 0 |> should equal 10uy
    LengthCounter.lookup 1 |> should equal 254uy
    LengthCounter.lookup 31 |> should equal 30uy
    LengthCounter.lookup 0xE0 |> should equal 10uy // 0xE0 &&& 0x1F = 0
