module FsNes.Libretro.FSharp.Tests.TransformsTests

open Xunit
open FsUnit.Xunit
open FsNes.Libretro.FSharp

[<Fact>]
let ``argbToXrgb8888 はアルファを落とし RGB を保つ`` () =
    let src = [| 0xFF123456u; 0x00ABCDEFu; 0xDEADBEEFu |]
    let dst = Array.zeroCreate<uint32> src.Length
    Transforms.argbToXrgb8888 src dst
    dst |> should equal [| 0x00123456u; 0x00ABCDEFu; 0x00ADBEEFu |]

[<Fact>]
let ``monoToStereoInto は各サンプルを左右へ複製して先頭に書く`` () =
    let stereo = Transforms.monoToStereoInto [| 10s; -20s; 30s |] (Array.zeroCreate 16)
    stereo.[..5] |> should equal [| 10s; 10s; -20s; -20s; 30s; 30s |]

[<Fact>]
let ``monoToStereoInto は空入力で先頭に何も書かない`` () =
    let dst = Array.create 4 7s
    let stereo = Transforms.monoToStereoInto [||] dst
    stereo |> Array.forall ((=) 7s) |> should equal true

[<Fact>]
let ``packButtons は bit0=A から bit7=Right に詰める`` () =
    Transforms.packButtons true false false false false false false true
    |> should equal 0x81uy

    Transforms.packButtons true true true true true true true true
    |> should equal 0xFFuy

    Transforms.packButtons false false false false false false false false
    |> should equal 0x00uy

[<Fact>]
let ``monoToStereoInto は dst が短いと作り直す`` () =
    let stereo = Transforms.monoToStereoInto [| 1s; 2s; 3s |] (Array.zeroCreate 2)
    stereo |> should equal [| 1s; 1s; 2s; 2s; 3s; 3s |]

[<Fact>]
let ``monoToStereoInto は足りる dst をそのまま使い回す`` () =
    let dst = Array.zeroCreate<int16> 16

    obj.ReferenceEquals(Transforms.monoToStereoInto [| 1s; 2s |] dst, dst)
    |> should equal true
