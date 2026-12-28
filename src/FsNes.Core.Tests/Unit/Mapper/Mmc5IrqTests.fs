module FsNes.Core.Tests.Unit.Mapper.Mmc5IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

[<Fact>]
let ``enable かつ scanline==compare で pending が立つ`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 100uy
    irq.SetEnable 0x80uy // bit7=enable
    irq.ClockScanline 100
    irq.Pending |> should equal true

[<Fact>]
let ``scanline != compare では pending は立たない`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 100uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 99
    irq.Pending |> should equal false
    irq.ClockScanline 101
    irq.Pending |> should equal false

[<Fact>]
let ``disable 中は compare 一致でも pending が立たない`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 100uy
    irq.SetEnable 0x00uy // bit7=0（disable）
    irq.ClockScanline 100
    irq.Pending |> should equal false

[<Fact>]
let ``Ack で pending がクリアされる`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 50uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 50
    irq.Pending |> should equal true
    irq.Ack()
    irq.Pending |> should equal false

[<Fact>]
let ``pending は次 scanline を跨いでも Ack まで保持される（level-sensitive）`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 50uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 50 // 発火
    irq.ClockScanline 51 // 別 scanline でも
    irq.ClockScanline 60
    irq.Pending |> should equal true // Ack まで保持

[<Fact>]
let ``SetEnable の bit7 以外は enable 判定に影響しない`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 10uy
    irq.SetEnable 0x7Fuy // bit7=0・下位は全部 1
    irq.ClockScanline 10
    irq.Pending |> should equal false // enable してない

[<Fact>]
let ``毎フレーム compare 一致で再発火する（scanline 自然 wrap）`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 30uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 30 // フレーム1で発火
    irq.Ack()
    irq.Pending |> should equal false
    irq.ClockScanline 30 // フレーム2の同 scanline で再発火
    irq.Pending |> should equal true

[<Fact>]
let ``FullSnapshot が compare/enabled/pending を捕捉する`` () =
    let irq = Mmc5Irq()
    irq.SetCompare 77uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 77 // pending=true
    let snap = irq.FullSnapshot()
    snap.Compare |> should equal 77
    snap.Enabled |> should equal true
    snap.Pending |> should equal true

[<Fact>]
let ``Restore で別インスタンスへ状態が復元される`` () =
    let src = Mmc5Irq()
    src.SetCompare 123uy
    src.SetEnable 0x80uy
    src.ClockScanline 123 // pending=true
    let snap = src.FullSnapshot()

    let dst = Mmc5Irq()
    dst.Restore snap
    dst.FullSnapshot() |> should equal snap
    dst.Pending |> should equal true

[<Fact>]
let ``Restore は snapshot 後の src 変化から独立（値コピー）`` () =
    let src = Mmc5Irq()
    src.SetCompare 10uy
    src.SetEnable 0x80uy
    let snap = src.FullSnapshot() // Compare=10/Enabled=true/Pending=false

    let dst = Mmc5Irq()
    dst.Restore snap
    src.SetCompare 200uy
    src.ClockScanline 200

    let d = dst.FullSnapshot()
    d.Compare |> should equal 10
    d.Enabled |> should equal true
    d.Pending |> should equal false
