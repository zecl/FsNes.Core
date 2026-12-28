module FsNes.Core.Tests.Unit.Mapper.Vrc3IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 出典: NESdev VRC3

/// latch を 4 nibble で組み立てる（$8000=0..$B000=3）。
let private setLatch (irq: Vrc3Irq) (v: int) =
    irq.SetLatchNibble(0, byte (v &&& 0xF))
    irq.SetLatchNibble(1, byte ((v >>> 4) &&& 0xF))
    irq.SetLatchNibble(2, byte ((v >>> 8) &&& 0xF))
    irq.SetLatchNibble(3, byte ((v >>> 12) &&& 0xF))

[<Fact>]
let ``latch は 4 nibble($8000-$B000)で 16bit を組み立てる`` () =
    let irq = Vrc3Irq()
    setLatch irq 0x4321
    irq.SetControl 0x02uy // E=1 → counter := latch
    irq.FullSnapshot().Counter |> should equal 0x4321
    irq.FullSnapshot().Latch |> should equal 0x4321

[<Fact>]
let ``control E=1 は counter を latch reload する`` () =
    let irq = Vrc3Irq()
    setLatch irq 0x1234
    irq.SetControl 0x02uy // E=1
    irq.FullSnapshot().Counter |> should equal 0x1234
    irq.FullSnapshot().Enabled |> should equal true

[<Fact>]
let ``16bit mode: overflow($FFFF→0)で IRQ 発火 + latch reload`` () =
    let irq = Vrc3Irq()
    setLatch irq 0xFFFD // reload 値
    irq.SetControl 0x02uy // E=1 / M=0(16bit) → counter=0xFFFD
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0xFFFE
    irq.TickCpuCycle() // 0xFFFF
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0x0000 → overflow 発火
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFD // latch reload

[<Fact>]
let ``8bit mode(M=1): 下位8bit で overflow + 上位8bit は保持`` () =
    let irq = Vrc3Irq()
    setLatch irq 0x12FD // 上位=0x12 / 下位=0xFD
    irq.SetControl 0x06uy // E=1 / M=1(8bit) → counter=0x12FD
    irq.TickCpuCycle() // 下位 0xFE
    irq.TickCpuCycle() // 0xFF
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 下位 overflow → 発火 + 下位 reload=0xFD・上位 0x12 保持
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0x12FD

[<Fact>]
let ``E=0（disable）は counter を進めない`` () =
    let irq = Vrc3Irq()
    setLatch irq 0x0010
    irq.SetControl 0x00uy // E=0 → reload せず・tick でも進まない

    for _ in 1..100 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0 // 初期のまま

[<Fact>]
let ``プリスケーラ無し=毎 CPU サイクル counter を +1（VRC4 の 341/-3 と別）`` () =
    let irq = Vrc3Irq()
    setLatch irq 0x0000
    irq.SetControl 0x02uy // E=1 → counter=0

    for _ in 1..5 do
        irq.TickCpuCycle()

    irq.FullSnapshot().Counter |> should equal 5 // 5 サイクルで +5（プリスケーラ無し）

[<Fact>]
let ``ack は pending クリア + A→E copy`` () =
    let irq = Vrc3Irq()
    setLatch irq 0xFFFF
    irq.SetControl 0x03uy // E=1 / A=1 → counter=0xFFFF
    irq.TickCpuCycle() // 0x0000 → 発火
    irq.Pending |> should equal true
    irq.Ack() // pending クリア + E := A(=1)
    irq.Pending |> should equal false
    irq.FullSnapshot().Enabled |> should equal true // A=1 ゆえ E 維持

[<Fact>]
let ``ack: A=0 なら ack で disable される（E := A=0）`` () =
    let irq = Vrc3Irq()
    setLatch irq 0xFFFF
    irq.SetControl 0x02uy // E=1 / A=0
    irq.TickCpuCycle() // 発火
    irq.Ack() // E := A(=0) → disable
    irq.FullSnapshot().Enabled |> should equal false

[<Fact>]
let ``control write は pending を ack する`` () =
    let irq = Vrc3Irq()
    setLatch irq 0xFFFF
    irq.SetControl 0x02uy
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.SetControl 0x02uy // control 再書込 → pending ack
    irq.Pending |> should equal false

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = Vrc3Irq()
    setLatch a 0xABCD
    a.SetControl 0x06uy // E=1 / M=1
    a.TickCpuCycle()
    a.TickCpuCycle()
    let snap = a.FullSnapshot()
    let b = Vrc3Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
