module FsNes.Core.Tests.Unit.Mapper.Fme7IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// counter は CPU サイクルごとに減り、$0000→$FFFF の wrap で発火する。出典: NESdev Sunsoft_FME-7

/// counter を lo/hi 2 byte で 16bit 直書き($E=lo / $F=hi・reload latch 無し)。
let private setCounter (irq: Fme7Irq) (v: int) =
    irq.SetCounterLo(byte (v &&& 0xFF))
    irq.SetCounterHi(byte ((v >>> 8) &&& 0xFF))

[<Fact>]
let ``$E/$F は counter を lo/hi 直書きする(reload latch 無し)`` () =
    let irq = Fme7Irq()
    setCounter irq 0x4321
    irq.FullSnapshot().Counter |> should equal 0x4321

[<Fact>]
let ``$D control: bit0=IRQ enable / bit7=counter enable(2bit 独立)`` () =
    let irq = Fme7Irq()
    irq.SetControl 0x81uy // bit7+bit0
    irq.FullSnapshot().CounterEnabled |> should equal true
    irq.FullSnapshot().IrqEnabled |> should equal true
    let irq2 = Fme7Irq()
    irq2.SetControl 0x80uy // counter enable のみ
    irq2.FullSnapshot().CounterEnabled |> should equal true
    irq2.FullSnapshot().IrqEnabled |> should equal false

[<Fact>]
let ``decrement-then-check: counter=1 → 0(発火せず) → 0xFFFF underflow で発火`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0001
    irq.SetControl 0x81uy // counter en + IRQ en(書込 ack 済)
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 1 → 0(==0xFFFF? no) 発火せず
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x0000
    irq.TickCpuCycle() // 0 → 0xFFFF で発火
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``0xFFFF は1cyc だけ通過=発火は 0x10000 周期に1回(居座り発火でない)`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0000
    irq.SetControl 0x81uy
    irq.TickCpuCycle() // 0 → 0xFFFF 発火
    irq.Pending |> should equal true
    irq.SetControl 0x81uy // ack(pending クリア・enable 維持)
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0xFFFF → 0xFFFE。発火せず
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0xFFFE

[<Fact>]
let ``2bit 独立: counterEnabled=false は decrement しない(counter 停止・発火せず)`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0010
    irq.SetControl 0x01uy // IRQ enable のみ・counter enable=false

    for _ in 1..100 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x0010 // 停止(不変)

[<Fact>]
let ``2bit 独立: counterEnabled=true & irqEnabled=false は counter 回るが発火せず`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0001
    irq.SetControl 0x80uy // counter enable のみ・IRQ enable=false
    irq.TickCpuCycle() // 1 → 0
    irq.TickCpuCycle() // 0 → 0xFFFF(underflow だが irqEnabled=false)
    irq.Pending |> should equal false // 発火せず
    irq.FullSnapshot().Counter |> should equal 0xFFFF // counter は回っている

[<Fact>]
let ``毎 CPU サイクル counter を -1(プリスケーラ無し)`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0100
    irq.SetControl 0x80uy // counter enable

    for _ in 1..5 do
        irq.TickCpuCycle()

    irq.FullSnapshot().Counter |> should equal 0xFB // 0x100 - 5

[<Fact>]
let ``$D 書込は pending を ack する`` () =
    let irq = Fme7Irq()
    setCounter irq 0x0000
    irq.SetControl 0x81uy
    irq.TickCpuCycle() // 0 → 0xFFFF 発火
    irq.Pending |> should equal true
    irq.SetControl 0x81uy // $D 再書込 → ack
    irq.Pending |> should equal false

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = Fme7Irq()
    setCounter a 0xABCD
    a.SetControl 0x81uy
    a.TickCpuCycle()
    a.TickCpuCycle()
    let snap = a.FullSnapshot()
    let b = Fme7Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
