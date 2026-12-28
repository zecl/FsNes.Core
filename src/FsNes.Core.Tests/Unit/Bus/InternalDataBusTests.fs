module FsNes.Core.Tests.Unit.Bus.InternalDataBusTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// 仕様: AccuracyCoin の Internal Data Bus。$4015 の bit 5 は CPU の内側のバスの値で、DMA が読んだ値は外のバスにだけ乗る

let private afterDmcStart (wait: int) : BusState =
    let bus = (TestHarness.create (CpuState.create ())).Ctx.Bus
    Bus.write bus 0x4010us 0x4Fuy |> ignore
    Bus.write bus 0x4013us 0x00uy |> ignore
    Bus.write bus 0x4015us 0x10uy |> ignore

    for _ in 1..wait do
        Bus.passCycle bus 0x0000us

    bus

/// 直前に value を読んでから $4015 を読む。DMA が $4015 の読みに重なったら、DMA が取った値も返す
let private readStatusAfter (bus: BusState) (value: byte) : byte * byte voption =
    let mutable halted = false
    let mutable fetched = ValueNone
    bus.Ram.[0] <- value
    Bus.readValue bus 0x0000us |> ignore

    bus.Tap.TraceDma(fun _ a v ->
        if a = 0x4015us then
            halted <- true
        elif halted then
            fetched <- ValueSome v)

    Bus.readValue bus 0x4015us, fetched

[<Theory>]
[<InlineData(0x00uy)>]
[<InlineData(0x20uy)>]
[<InlineData(0xDFuy)>]
[<InlineData(0xFFuy)>]
let ``$4015 の bit 5 は、DMA が重なっても直前に CPU が読んだ値のまま`` (value: byte) =
    let mutable overlapped = 0

    for wait in 400..520 do
        let bus = afterDmcStart wait
        let status, fetched = readStatusAfter bus value
        Assert.Equal(value &&& 0x20uy, status &&& 0x20uy)

        match fetched with
        | ValueSome b ->
            overlapped <- overlapped + 1
            Assert.Equal(b, bus.DataBus)
        | ValueNone -> Assert.Equal(value, bus.DataBus)

    Assert.True(overlapped > 0)

[<Fact>]
let ``DMA が重なった次の $4015 は、そのとき直前の値を見る`` () =
    let mutable overlapped = 0

    for wait in 400..520 do
        let bus = afterDmcStart wait
        let _, fetched = readStatusAfter bus 0x20uy

        if fetched.IsSome then
            overlapped <- overlapped + 1

        let status, _ = readStatusAfter bus 0x00uy
        Assert.Equal(0uy, status &&& 0x20uy)

    Assert.True(overlapped > 0)
