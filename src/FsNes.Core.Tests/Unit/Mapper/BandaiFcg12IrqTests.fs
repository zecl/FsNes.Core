module FsNes.Core.Tests.Unit.Mapper.BandaiFcg12IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// FCG-1/2（submapper 4）は $x00B / $x00C が counter を直に書き、$x00A は enable と ack だけ。
// LZ93D50（submapper 5）は latch を $x00A で counter へ移す。BandaiFcgIrq(true) が前者、BandaiFcgIrq(false) が後者。
// 出典: NESdev INES_Mapper_016

let private setCounter (irq: BandaiFcgIrq) (v: int) =
    irq.SetLatchLo(byte (v &&& 0xFF)) // direct モードでは counter lo 直書き
    irq.SetLatchHi(byte ((v >>> 8) &&& 0xFF)) // direct モードでは counter hi 直書き

[<Fact>]
let ``direct mode: $x00B/$x00C は counter を直接組み立てる（reload 経由でない）`` () =
    let irq = BandaiFcgIrq(true)
    setCounter irq 0x4321
    irq.FullSnapshot().Counter |> should equal 0x4321

[<Fact>]
let ``direct mode: $x00A control は counter を reload しない（enable+ack のみ）`` () =
    let irq = BandaiFcgIrq(true)
    setCounter irq 0x00AA // counter=0x00AA 直書き
    irq.SetControl 0x01uy // enable。counter は変わらない
    irq.FullSnapshot().Counter |> should equal 0x00AA
    irq.FullSnapshot().Enabled |> should equal true

[<Fact>]
let ``direct mode: 数え方と IRQ は sub5 と同じ（0 になった tick で IRQ）`` () =
    let irq = BandaiFcgIrq(true)
    setCounter irq 0x0002
    irq.SetControl 0x01uy
    irq.TickCpuCycle()
    irq.Pending |> should equal false
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0

[<Fact>]
let ``direct mode: control write は pending を ack する`` () =
    let irq = BandaiFcgIrq(true)
    setCounter irq 0x0001
    irq.SetControl 0x01uy
    irq.TickCpuCycle()
    irq.Pending |> should equal true
    irq.SetControl 0x00uy
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0

[<Fact>]
let ``direct mode: enable=0 は counter を進めない`` () =
    let irq = BandaiFcgIrq(true)
    setCounter irq 0x0010
    irq.SetControl 0x00uy // enable=0

    for _ in 1..50 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x10

[<Fact>]
let ``sub5 モード(false)は $x00A で latch を counter へ移す`` () =
    let irq = BandaiFcgIrq(false)
    irq.SetLatchLo 0x34uy
    irq.SetLatchHi 0x12uy // reload=0x1234
    irq.SetControl 0x01uy // sub5: counter := reload
    irq.FullSnapshot().Counter |> should equal 0x1234
