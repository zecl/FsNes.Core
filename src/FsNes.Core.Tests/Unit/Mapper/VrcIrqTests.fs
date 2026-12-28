module FsNes.Core.Tests.Unit.Mapper.VrcIrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// control は bit2=M（1 で cycle mode）・bit1=E（enable）・bit0=A（ack 後の enable）。
// scanline mode はプリスケーラ 341 を毎サイクル 3 ずつ引き、0 以下で counter を進める。
// 出典: https://www.nesdev.org/wiki/VRC_IRQ

let private ctrl m e a =
    (if m then 0x04uy else 0uy)
    ||| (if e then 0x02uy else 0uy)
    ||| (if a then 0x01uy else 0uy)

[<Fact>]
let ``cycle mode: counter が $FF に達した次 clock で発火し latch reload`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xDuy // latch = 0xFD（lo=0xD）
    irq.SetLatchHi 0xFuy // hi=0xF → latch=0xFD
    irq.SetControl(ctrl true true false) // M=1(cycle)/E=1 → counter=latch=0xFD reload
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 0xFD→0xFE
    irq.TickCpuCycle() // 0xFE→0xFF
    irq.Pending |> should equal false
    irq.TickCpuCycle() // clock 時 counter=$FF → reload 0xFD + 発火
    irq.Pending |> should equal true

[<Fact>]
let ``cycle mode: $F003 ack で pending クリア + A→E copy`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xFuy
    irq.SetLatchHi 0xFuy // latch=0xFF
    irq.SetControl(ctrl true true true) // M=1/E=1/A=1 → counter=0xFF
    irq.TickCpuCycle() // clock 時 $FF → reload+発火
    irq.Pending |> should equal true
    irq.Ack() // pending クリア・A(=1)→E copy
    irq.Pending |> should equal false

[<Fact>]
let ``E=0 のときカウンタもプリスケーラも進まない`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xFuy
    irq.SetLatchHi 0xFuy
    irq.SetControl(ctrl true false false) // E=0（disabled）

    for _ in 1..10 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false

[<Fact>]
let ``scanline mode: 114 CPU サイクルでカウンタ 1 clock（341/3 の最初）`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xFuy
    irq.SetLatchHi 0xFuy // latch=0xFF → 1 clock で発火
    irq.SetControl(ctrl false true false) // M=0(scanline)/E=1 → counter=0xFF・プリスケーラ reset

    for _ in 1..113 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false // 113 では未 clock
    irq.TickCpuCycle() // 114 サイクル目で clock → counter=$FF → 発火
    irq.Pending |> should equal true

[<Fact>]
let ``scanline mode: latch 値ぶんの clock で発火（latch=0xFE は 2 回 clock）`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xEuy
    irq.SetLatchHi 0xFuy // latch=0xFE → 0xFE→0xFF→(次 clock で発火)=2 clock
    irq.SetControl(ctrl false true false) // scanline mode

    for _ in 1..227 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.TickCpuCycle() // 228 サイクル目=2 回目 clock → $FF → 発火
    irq.Pending |> should equal true

[<Fact>]
let ``latch lo/hi は 8bit を合成`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xAuy // lo nibble
    irq.SetLatchHi 0x5uy // hi nibble → latch=0x5A
    irq.SetControl(ctrl true true false) // cycle/E=1 → counter=0x5A
    // 0x5A から 0xFF まで 0xA5=165 clock、次で発火
    for _ in 1 .. (0xFF - 0x5A) do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true

[<Fact>]
let ``FullSnapshot/Restore で全状態を round-trip`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0x3uy
    irq.SetLatchHi 0x7uy
    irq.SetControl(ctrl true true true)
    irq.TickCpuCycle()
    irq.TickCpuCycle()
    let snap = irq.FullSnapshot()

    let irq2 = VrcIrq()
    irq2.Restore snap
    irq2.Pending |> should equal irq.Pending

    let fire (u: VrcIrq) =
        let mutable n = 0

        while not u.Pending && n < 300 do
            u.TickCpuCycle()
            n <- n + 1

        n

    fire irq2 |> should equal (fire irq)

[<Fact>]
let ``SetLatch(8bit): VRC6 の $F000 単一書込で latch 全 8bit を設定`` () =
    let irq = VrcIrq()
    irq.SetLatch 0xFFuy // 8bit 単一 → latch=0xFF（1 clock で発火）
    irq.SetControl(ctrl true true false) // cycle/E=1 → counter=0xFF
    irq.Pending |> should equal false
    irq.TickCpuCycle() // clock 時 $FF → 発火
    irq.Pending |> should equal true

[<Fact>]
let ``SetLatch(8bit): SetLatchLo/Hi(VRC4) と独立に全 8bit を上書き`` () =
    let irq = VrcIrq()
    irq.SetLatchLo 0xAuy
    irq.SetLatchHi 0x5uy // VRC4 分割で latch=0x5A
    irq.SetLatch 0xC3uy // VRC6 単一で latch=0xC3 に上書き
    irq.SetControl(ctrl true true false)
    // 0xC3 から 0xFF まで 0x3C=60 clock、次で発火
    for _ in 1 .. (0xFF - 0xC3) do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.TickCpuCycle()
    irq.Pending |> should equal true
