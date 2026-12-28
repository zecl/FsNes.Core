module FsNes.Core.Tests.Unit.Mapper.Namco163IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 15bit の up-counter。$7FFF で発火して止まり、$5000 / $5800 への書き込みで ack。出典: NESdev INES_Mapper_019

[<Fact>]
let ``$5000/$5800 で 15bit counter 設定・$5800 bit7 で enable→$7FFF 到達で発火`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFDuy // counter 下位8bit = 0xFD
    irq.SetCounterHigh 0xFFuy // 上位7bit=0x7F + enable(bit7) → counter=0x7FFD, enabled
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0x7FFE
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0x7FFF → 発火
    irq.Pending |> should equal true

[<Fact>]
let ``enable しなければ発火しない（bit7=0）`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFEuy
    irq.SetCounterHigh 0x7Fuy // 上位7bit=0x7F・enable(bit7)=0 → counter=0x7FFE, disabled

    for _ in 1..10 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false

[<Fact>]
let ``$7FFF 到達後は飽和停止（counter 不変・reload しない）`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFEuy
    irq.SetCounterHigh 0xFFuy // 0x7FFE, enabled
    irq.TickCpuCycle() // 0x7FFF 発火
    irq.Pending |> should equal true
    irq.TickCpuCycle() // 飽和停止（counter は 0x7FFF のまま）
    irq.FullSnapshot().Counter |> should equal 0x7FFF

[<Fact>]
let ``$5000 write は pending を ack`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFEuy
    irq.SetCounterHigh 0xFFuy
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.SetCounterLow 0x00uy // ack
    irq.Pending |> should equal false

[<Fact>]
let ``$5800 write も pending を ack`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFEuy
    irq.SetCounterHigh 0xFFuy
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.SetCounterHigh 0x80uy // ack（enable 維持・counter 上位=0）
    irq.Pending |> should equal false

[<Fact>]
let ``$5000 は counter 下位8bit のみ更新（上位/enable 保持）`` () =
    let irq = Namco163Irq()
    irq.SetCounterHigh 0xFFuy // 上位=0x7F, enabled, counter=0x7F00
    irq.SetCounterLow 0x12uy // 下位=0x12 → counter=0x7F12（上位保持）
    irq.FullSnapshot().Counter |> should equal 0x7F12
    irq.FullSnapshot().Enabled |> should equal true

[<Fact>]
let ``read は counter 値を返す（$5000=low8 / $5800=high7+enable bit7）`` () =
    let irq = Namco163Irq()
    irq.SetCounterHigh 0xFFuy // enable(bit7) + 上位0x7F
    irq.SetCounterLow 0x34uy // counter=0x7F34
    irq.ReadCounterLow() |> should equal 0x34uy // 下位8bit
    irq.ReadCounterHigh() |> should equal 0xFFuy // 上位0x7F | enable 0x80

[<Fact>]
let ``read は ack しない（NESdev: write のみ ack）`` () =
    let irq = Namco163Irq()
    irq.SetCounterLow 0xFEuy
    irq.SetCounterHigh 0xFFuy
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.ReadCounterLow() |> ignore
    irq.ReadCounterHigh() |> ignore
    irq.Pending |> should equal true // read は副作用なし=pending 維持

[<Fact>]
let ``FullSnapshot/Restore は全フィールドを往復する`` () =
    let a = Namco163Irq()
    a.SetCounterLow 0x34uy
    a.SetCounterHigh 0x92uy // enable(bit7) + 上位0x12
    a.TickCpuCycle()
    let snap = a.FullSnapshot()

    let b = Namco163Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
