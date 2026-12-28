module FsNes.Core.Tests.Unit.Mapper.IremH3001IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 16bit の down-counter。0 に届いたら発火し、wrap せずに 0 で止まる。出典: NESdev INES_Mapper_065

/// reload を hi/lo 2 byte で 16bit 設定（$9005=hi / $9006=lo）。
let private setReload (irq: IremH3001Irq) (v: int) =
    irq.SetReloadHi(byte ((v >>> 8) &&& 0xFF))
    irq.SetReloadLo(byte (v &&& 0xFF))

[<Fact>]
let ``$9005/$9006 は reload を hi/lo で組む・$9004 で counter へロード`` () =
    let irq = IremH3001Irq()
    setReload irq 0x1234
    irq.ReloadCounter()
    irq.FullSnapshot().Reload |> should equal 0x1234
    irq.FullSnapshot().Counter |> should equal 0x1234

[<Fact>]
let ``enable + reload=3 → 3 サイクルで発火・その後 stop`` () =
    let irq = IremH3001Irq()
    setReload irq 3
    irq.ReloadCounter()
    irq.SetEnable 0x80uy // enable(書込 ack 済)
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 3 → 2
    irq.TickCpuCycle() // 2 → 1
    irq.Pending |> should equal false
    irq.TickCpuCycle() // 1 → 0 発火
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0
    irq.TickCpuCycle() // 0 で止まる（wrap しない）
    irq.FullSnapshot().Counter |> should equal 0

[<Fact>]
let ``発火しても enable は残り、0 で止まって 2 発目は出ない`` () =
    let irq = IremH3001Irq()
    setReload irq 2
    irq.ReloadCounter()
    irq.SetEnable 0x80uy
    irq.TickCpuCycle()
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.FullSnapshot().Enabled |> should equal true
    irq.SetEnable 0x80uy

    for _ in 1..0x20000 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0

[<Fact>]
let ``発火のあと $9004 だけで再ロードすれば $9003 を書き直さずに数え直す`` () =
    let irq = IremH3001Irq()
    setReload irq 2
    irq.ReloadCounter()
    irq.SetEnable 0x80uy
    irq.TickCpuCycle()
    irq.TickCpuCycle()
    irq.ReloadCounter()
    irq.Pending |> should equal false
    irq.TickCpuCycle()
    irq.TickCpuCycle()
    irq.Pending |> should equal true

[<Fact>]
let ``counter=0 で enable しても発火しない`` () =
    let irq = IremH3001Irq()
    irq.SetEnable 0x80uy

    for _ in 1..10 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false

[<Fact>]
let ``disable 中は counter を進めない`` () =
    let irq = IremH3001Irq()
    setReload irq 5
    irq.ReloadCounter()
    irq.SetEnable 0x00uy // disable

    for _ in 1..100 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 5 // 停止（不変）

[<Fact>]
let ``$9003 書込は pending を ack する`` () =
    let irq = IremH3001Irq()
    setReload irq 1
    irq.ReloadCounter()
    irq.SetEnable 0x80uy
    irq.TickCpuCycle() // 1 → 0 発火
    irq.Pending |> should equal true
    irq.SetEnable 0x80uy // 再書込 → ack
    irq.Pending |> should equal false

[<Fact>]
let ``$9004 reload 書込も pending を ack する`` () =
    let irq = IremH3001Irq()
    setReload irq 1
    irq.ReloadCounter()
    irq.SetEnable 0x80uy
    irq.TickCpuCycle() // 発火
    irq.Pending |> should equal true
    irq.ReloadCounter() // reload + ack
    irq.Pending |> should equal false

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = IremH3001Irq()
    setReload a 0xABCD
    a.ReloadCounter()
    a.SetEnable 0x80uy
    a.TickCpuCycle()
    a.TickCpuCycle()
    let snap = a.FullSnapshot()
    let b = IremH3001Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
