module FsNes.Core.Tests.Unit.Bus.Mmc3CatchUpBusTests

open System.Text
open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private newBusOf (mapper: int) (state: MapperState) (deferred: bool) : BusState =
    let cart =
        { Header =
            { Mapper = mapper
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = Array.zeroCreate<byte> 0x2000
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus =
        Bus.create cart state (PpuState.create ()) (PpuBus(cart.ChrRom, Horizontal))

    bus.PpuDeferred <- bus.PpuDeferred && deferred
    bus

let private newBus = newBusOf 4 (Mmc3 Mapper4.initial)

let private newTc0690 = newBusOf 48 (TaitoTc0690(Mapper33.initial Horizontal))

let private write (bus: BusState) (addr: uint16) (value: byte) = Bus.write bus addr value |> ignore

let private setup (enable: bool) (render: bool) (bus: BusState) =
    write bus 0x2000us 0x08uy
    write bus 0xC000us 0uy
    write bus 0xC001us 0uy

    if enable then
        write bus 0xE001us 0uy

    if render then
        write bus 0x2001us 0x18uy

let private setupTc0690 (enable: bool) (render: bool) (bus: BusState) =
    write bus 0x2000us 0x08uy
    write bus 0xC000us 0xFFuy
    write bus 0xC001us 0uy

    if enable then
        write bus 0xC002us 0uy

    if render then
        write bus 0x2001us 0x18uy

let private runOn
    (create: bool -> BusState)
    (readAt: int -> uint16)
    (deferred: bool)
    (prepare: BusState -> unit)
    (actionAt: int)
    (action: BusState -> unit)
    (stopAt: int)
    : string * int =
    let bus = create deferred
    prepare bus
    let seen = StringBuilder()
    let mutable maxPending = 0

    for n in 0 .. stopAt - 1 do
        if n = actionAt then
            action bus

        Bus.read bus (readAt n) |> ignore
        maxPending <- max maxPending (bus.PpuPending + bus.Lag)
        seen.Append(if Bus.irqPolled bus then '1' else '0') |> ignore

    let ppu = bus.Ppu
    let s = bus.Sync

    $"{ppu.Scanline}:{ppu.Cycle} {bus.Irq.FullSnapshot()} last={s.LastIrq} cpu={seen}", maxPending

let private compareOn
    (create: bool -> BusState)
    (readAt: int -> uint16)
    (prepare: BusState -> unit)
    (action: BusState -> unit)
    =
    let mutable batched = 0

    for actionAt in 20..230 do
        for stopAt in actionAt + 1 .. actionAt + 12 do
            let slow, _ = runOn create readAt false prepare actionAt action stopAt
            let fast, pending = runOn create readAt true prepare actionAt action stopAt
            Assert.Equal($"{actionAt}/{stopAt} {slow}", $"{actionAt}/{stopAt} {fast}")
            batched <- max batched pending

    Assert.True(batched > 10, $"まとめて進めた最大 {batched} サイクル")

let private ram (_: int) : uint16 = 0x0000us

let private compare = compareOn newBus ram

[<Fact>]
let ``A12 の予定の前後で IRQ を有効にしても、毎サイクルの道と同じサイクルで IRQ が見える`` () =
    compare (setup false true) (fun bus -> write bus 0xE001us 0uy)

[<Fact>]
let ``A12 の予定の前後で IRQ を下ろしても、毎サイクルの道と同じサイクルで IRQ が見える`` () =
    compare (setup true true) (fun bus -> write bus 0xE000us 0uy)

[<Fact>]
let ``A12 の予定の前後で描画を切っても、毎サイクルの道と一致する`` () =
    compare (setup true true) (fun bus -> write bus 0x2001us 0uy)

[<Fact>]
let ``A12 の予定の前後で描画を入れても、毎サイクルの道と一致する`` () =
    compare (setup true false) (fun bus -> write bus 0x2001us 0x18uy)

[<Fact>]
let ``CPU が $2006 と $2007 で A12 を上げ下げしても、フィルタの閾値の前後で毎サイクルの道と一致する`` () =
    compare (setup true true) (fun bus ->
        write bus 0x2006us 0x10uy
        write bus 0x2006us 0x00uy
        Bus.read bus 0x2007us |> ignore
        write bus 0x2006us 0x00uy
        write bus 0x2006us 0x00uy)

[<Fact>]
let ``MMC3 と TC0690 のバスは追いつき方式で作られる`` () =
    Assert.True((newBus true).PpuDeferred)
    Assert.True((newTc0690 true).PpuDeferred)

[<Fact>]
let ``TC0690: 4 サイクル遅れる IRQ が、有効・無効・受け取りをどこで書いても毎サイクルの道と同じサイクルで見える`` () =
    for prepare, register in
        [ setupTc0690 false true, 0xC002us
          setupTc0690 true true, 0xC003us
          setupTc0690 true true, 0xC000us ] do
        compareOn newTc0690 ram prepare (fun bus -> write bus register 0xFFuy)

[<Fact>]
let ``TC0690: 描画の入り切りの前後でも、毎サイクルの道と一致する`` () =
    compareOn newTc0690 ram (setupTc0690 true true) (fun bus -> write bus 0x2001us 0uy)
    compareOn newTc0690 ram (setupTc0690 true false) (fun bus -> write bus 0x2001us 0x18uy)

[<Fact>]
let ``TC0690: IRQ が遅れて立つサイクルに PPU のレジスタを読んでも、1 サイクル早く見えない`` () =
    let mutable rises = 0

    for at in 0..400 do
        let readAt n = if n = at then 0x2002us else 0x0000us

        let see deferred =
            runOn newTc0690 readAt deferred (setupTc0690 true true) -1 ignore (at + 6)

        let slow, _ = see false
        Assert.Equal($"{at} {slow}", $"{at} {fst (see true)}")

        if slow.Contains "01" then
            rises <- rises + 1

    Assert.True(rises > 0, "IRQ が立つ所を一度も通っていない")
