module FsNes.Core.Tests.Unit.Replay.Sha256Tests

open System
open Xunit
open FsUnit.Xunit
open FsNes.Core

let private reference (data: byte[]) =
    Security.Cryptography.SHA256.HashData data
    |> Convert.ToHexString
    |> fun s -> s.ToLowerInvariant()

[<Fact>]
let ``abc は FIPS 180-2 の値になる`` () =
    Sha256.hex "abc"B
    |> should equal "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

// 55 / 56 / 64 バイトは長さを書く 8 バイトがブロックをまたぐかどうかの境目
[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(55)>]
[<InlineData(56)>]
[<InlineData(63)>]
[<InlineData(64)>]
[<InlineData(65)>]
[<InlineData(40976)>]
let ``.NET の SHA256 と同じ値になる`` (n: int) =
    let data = Array.init n (fun i -> byte ((i * 31 + 7) % 256))
    Sha256.hex data |> should equal (reference data)
