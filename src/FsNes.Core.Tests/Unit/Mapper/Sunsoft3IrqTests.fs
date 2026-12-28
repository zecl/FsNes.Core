module FsNes.Core.Tests.Unit.Mapper.Sunsoft3IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 16bit の down-counter。$0000→$FFFF の wrap で発火して止まる（0 で発火する Irem H3001 より 1 サイクル遅い）。
// ack は A11=0 の $8000-$FFFF への書き込み。出典: NESdev INES_Mapper_067
/// $C800 へ 2 回書いて 16bit counter を設定（1 回目=上位 / 2 回目=下位）。
let private writeCounter (irq: Sunsoft3Irq) (v: int) =
    irq.WriteCounter(byte ((v >>> 8) &&& 0xFF)) // 1 回目 = 上位
    irq.WriteCounter(byte (v &&& 0xFF)) // 2 回目 = 下位

[<Fact>]
let ``$C800 write-twice は 1回目が上位・2回目が下位`` () =
    let irq = Sunsoft3Irq()
    irq.WriteCounter 0x12uy
    irq.WriteCounter 0x34uy
    irq.FullSnapshot().Counter |> should equal 0x1234

[<Fact>]
let ``発火境界: counter=1 は 1tick で未発火・2tick 目に発火(0 でなく 0xFFFF underflow)`` () =
    let irq = Sunsoft3Irq()
    writeCounter irq 1
    irq.SetControl 0x10uy // enable
    irq.TickCpuCycle() // 1 → 0
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0
    irq.TickCpuCycle() // 0 → 0xFFFF underflow で発火
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``発火境界: counter=3 はちょうど 4tick 目に発火`` () =
    let irq = Sunsoft3Irq()
    writeCounter irq 3
    irq.SetControl 0x10uy

    for _ in 1..3 do // 3 → 2 → 1 → 0
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0 → 0xFFFF 発火
    irq.Pending |> should equal true

[<Fact>]
let ``発火時に自身を disable する（1 発だけ）`` () =
    let irq = Sunsoft3Irq()
    writeCounter irq 1
    irq.SetControl 0x10uy
    irq.TickCpuCycle()
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.FullSnapshot().Enabled |> should equal false
    irq.TickCpuCycle()
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``disable 中は counter を進めない`` () =
    let irq = Sunsoft3Irq()
    writeCounter irq 5
    irq.SetControl 0x00uy // bit4=0 → disable

    for _ in 1..100 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 5

[<Fact>]
let ``$D800 書込は pending を ack しない、Acknowledge で下りる`` () =
    let irq = Sunsoft3Irq()
    writeCounter irq 1
    irq.SetControl 0x10uy
    irq.TickCpuCycle()
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.SetControl 0x10uy
    irq.Pending |> should equal true
    irq.FullSnapshot().Enabled |> should equal true
    irq.Acknowledge()
    irq.Pending |> should equal false

[<Fact>]
let ``$D800 書込は write-twice の toggle をリセットする`` () =
    let irq = Sunsoft3Irq()
    irq.WriteCounter 0xAAuy // 1 回目（上位）→ toggle は「次は下位」へ
    irq.SetControl 0x00uy // toggle をリセット → 次の $C800 はまた上位扱い
    irq.WriteCounter 0x12uy // 上位として入る
    irq.WriteCounter 0x34uy // 下位
    irq.FullSnapshot().Counter |> should equal 0x1234

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = Sunsoft3Irq()
    a.WriteCounter 0xABuy // toggle を立てたまま（latch=true）スナップ
    let snap = a.FullSnapshot()
    let b = Sunsoft3Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
    // toggle も復元されるので、次の書き込みは下位として入る
    b.WriteCounter 0xCDuy
    b.FullSnapshot().Counter |> should equal 0xABCD
