module FsNes.Core.Tests.Unit.Mapper.Mmc5RuntimeTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

[<Fact>]
let ``乗算器: 0x12 * 0x10 = 0x0120（lo=0x20 / hi=0x01）`` () =
    let rt = Mmc5Runtime()
    rt.SetMultiplicand 0x12uy
    rt.SetMultiplier 0x10uy
    rt.ProductLow |> should equal 0x20uy
    rt.ProductHigh |> should equal 0x01uy

[<Fact>]
let ``乗算器: 0xFF * 0xFF = 0xFE01（lo=0x01 / hi=0xFE）`` () =
    let rt = Mmc5Runtime()
    rt.SetMultiplicand 0xFFuy
    rt.SetMultiplier 0xFFuy
    rt.ProductLow |> should equal 0x01uy
    rt.ProductHigh |> should equal 0xFEuy

[<Fact>]
let ``乗算器: 初期は 0（0*0）`` () =
    let rt = Mmc5Runtime()
    rt.ProductLow |> should equal 0uy
    rt.ProductHigh |> should equal 0uy

[<Fact>]
let ``ExRAM: 書いた値を読み戻せる`` () =
    let rt = Mmc5Runtime()
    rt.WriteExRam(5, 0xABuy)
    rt.ReadExRam 5 |> should equal 0xABuy

[<Fact>]
let ``ExRAM: off は 1KB(0-1023)に丸める`` () =
    let rt = Mmc5Runtime()
    rt.WriteExRam(0x400 + 5, 0xCDuy) // 0x405 → off 5 に wrap
    rt.ReadExRam 5 |> should equal 0xCDuy

[<Fact>]
let ``ExRAM: 未書込は 0`` () =
    let rt = Mmc5Runtime()
    rt.ReadExRam 100 |> should equal 0uy
