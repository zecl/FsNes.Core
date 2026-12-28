module FsNes.Core.Tests.Unit.Mapper.BandaiFcgIrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// LZ93D50（mapper 16 submapper 5）の IRQ は 16bit の down-counter で、0 を持ったときに発火する。
// $x00A の書き込みは ack し、latch を counter へ移し、enable を替える。出典: NESdev INES_Mapper_016

/// latch を lo/hi 2 byte で 16bit を組み立てる（$x00B=lo / $x00C=hi）。
let private setLatch (irq: BandaiFcgIrq) (v: int) =
    irq.SetLatchLo(byte (v &&& 0xFF))
    irq.SetLatchHi(byte ((v >>> 8) &&& 0xFF))

[<Fact>]
let ``latch は lo/hi 2 byte($x00B/$x00C)で 16bit を組み立てる`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x4321
    irq.SetControl 0x01uy // enable → counter := reload(latch)
    irq.FullSnapshot().Reload |> should equal 0x4321
    irq.FullSnapshot().Counter |> should equal 0x4321

[<Fact>]
let ``control enable(bit0=1) は counter を latch reload する`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x1234
    irq.SetControl 0x01uy // enable
    irq.FullSnapshot().Counter |> should equal 0x1234
    irq.FullSnapshot().Enabled |> should equal true

[<Fact>]
let ``control write は enable=0 でも counter を latch reload する（sub5 は無条件 copy）`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x00AA
    irq.SetControl 0x00uy // enable=0 でも counter=reload
    irq.FullSnapshot().Counter |> should equal 0x00AA
    irq.FullSnapshot().Enabled |> should equal false

[<Fact>]
let ``16bit down-counter: 0 になった tick で IRQ。次の tick で 0xFFFF へ回り、IRQ は ack まで残る`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0002
    irq.SetControl 0x01uy
    irq.Pending |> should equal false
    irq.TickCpuCycle()
    irq.Pending |> should equal false
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``counter が 0 のまま enable すると、その書き込みで IRQ`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0000
    irq.SetControl 0x01uy
    irq.Pending |> should equal true

[<Fact>]
let ``counter が 0 でも enable=0 の書き込みでは IRQ を出さない`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0000
    irq.SetControl 0x00uy
    irq.Pending |> should equal false

[<Fact>]
let ``enable=0（disable）は counter を進めない`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0010
    irq.SetControl 0x00uy // enable=0（counter=reload=0x10 だが tick で進まない）

    for _ in 1..100 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x10 // reload 値のまま

[<Fact>]
let ``毎 CPU サイクル counter を -1（ダウンカウンタ・プリスケーラ無し）`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0100
    irq.SetControl 0x01uy // enable → counter=0x100

    for _ in 1..5 do
        irq.TickCpuCycle()

    irq.FullSnapshot().Counter |> should equal 0xFB // 0x100 - 5

[<Fact>]
let ``$x00B/$x00C は latch(reload)を書く=counter を直接書かない`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0050
    irq.SetControl 0x01uy // counter=0x50
    irq.SetLatchLo 0x99uy // reload lo 更新 → reload=0x99 だが counter は 0x50 のまま
    irq.FullSnapshot().Counter |> should equal 0x50
    irq.FullSnapshot().Reload |> should equal 0x99

[<Fact>]
let ``control write は pending を ack する（別 ack レジスタ無し）`` () =
    let irq = BandaiFcgIrq()
    setLatch irq 0x0001
    irq.SetControl 0x01uy
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.SetControl 0x01uy
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 1

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = BandaiFcgIrq()
    setLatch a 0xABCD
    a.SetControl 0x01uy // enable / counter=0xABCD
    a.TickCpuCycle()
    a.TickCpuCycle()
    let snap = a.FullSnapshot()
    let b = BandaiFcgIrq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
