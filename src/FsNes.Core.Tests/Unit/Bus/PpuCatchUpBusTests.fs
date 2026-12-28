module FsNes.Core.Tests.Unit.Bus.PpuCatchUpBusTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private newBus (deferred: bool) : BusState =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus = Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
    bus.PpuDeferred <- deferred
    bus

let private idle (bus: BusState) (cycles: int) : unit =
    for _ in 1..cycles do
        Bus.read bus 0x0000us |> ignore

let private vblankCycle =
    let bus = newBus false
    let mutable n = 0

    while bus.Ppu.Scanline <> PpuTiming.VBlankStartLine do
        idle bus 1
        n <- n + 1

    n

let private syncText (bus: BusState) : string =
    let ppu = bus.Ppu
    let s = bus.Sync
    $"{ppu.Scanline}:{ppu.Cycle} st={ppu.Status} want={s.WantNmi} last={s.LastNmi}"

[<Fact>]
let ``VBlank の前後 1 サイクルずつで $2002 を読んだ値と、そのあとの状態が毎サイクルの道と一致する`` () =
    for offset in vblankCycle - 3 .. vblankCycle + 3 do
        let slow = newBus false
        let fast = newBus true
        idle slow offset
        idle fast offset
        let _, v1 = Bus.read slow 0x2002us
        let _, v2 = Bus.read fast 0x2002us
        idle slow 5
        idle fast 5
        Assert.Equal($"{offset} {v1} {syncText slow}", $"{offset} {v2} {syncText fast}")

[<Fact>]
let ``VBlank の前後 1 サイクルずつで $2000 に NMI 有効を書いたあとの NMI の線が毎サイクルの道と一致する`` () =
    for offset in vblankCycle - 3 .. vblankCycle + 3 do
        let slow = newBus false
        let fast = newBus true
        idle slow offset
        idle fast offset
        Bus.write slow 0x2000us 0x80uy |> ignore
        Bus.write fast 0x2000us 0x80uy |> ignore

        for k in 0..3 do
            Assert.Equal($"{offset}+{k} {Bus.consumeNmiPending slow}", $"{offset}+{k} {Bus.consumeNmiPending fast}")
            idle slow 1
            idle fast 1

[<Fact>]
let ``NMI を有効にしたまま VBlank をまたぐと、NMI の線が毎サイクルの道と同じサイクルで立つ`` () =
    let slow = newBus false
    let fast = newBus true
    Bus.write slow 0x2000us 0x80uy |> ignore
    Bus.write fast 0x2000us 0x80uy |> ignore
    let mutable rose = -1

    for n in 1 .. vblankCycle + 10 do
        idle slow 1
        idle fast 1
        let a = Bus.consumeNmiPending slow
        Assert.Equal($"{n} {a}", $"{n} {Bus.consumeNmiPending fast}")

        if a && rose < 0 then
            rose <- n

    Assert.True(rose > 0)

[<Fact>]
let ``進めていない分を抱えたままでも、フレーム数は毎サイクルの道と同じサイクルで増える`` () =
    let slow = newBus false
    let fast = newBus true
    Bus.write slow 0x2001us 0x08uy |> ignore
    Bus.write fast 0x2001us 0x08uy |> ignore

    for n in 1 .. 3 * 29781 do
        idle slow 1
        idle fast 1
        Assert.Equal($"{n} {slow.PpuLive.FrameCount}", $"{n} {fast.PpuLive.FrameCount}")

    Assert.True(slow.PpuLive.FrameCount >= 2UL)

[<Fact>]
let ``まだ進めていない分を抱えたまま PPU を差し替えると、古い PPU を進めてから替わる`` () =
    let slow = newBus false
    let fast = newBus true
    let old = fast.Ppu
    idle slow 500
    idle fast 500
    Assert.True(fast.PpuPending + fast.Lag > 0)

    let fresh = PpuState.create ()
    let start = $"{fresh.Scanline}:{fresh.Cycle}"
    fast.Ppu <- fresh

    Assert.Equal($"{slow.Ppu.Scanline}:{slow.Ppu.Cycle}", $"{old.Scanline}:{old.Cycle}")
    Assert.Equal(start, $"{fast.Ppu.Scanline}:{fast.Ppu.Cycle}")

let private bandaiWithIrq (latch: byte) : MapperState =
    let cart =
        { Header =
            { Mapper = 16
              PrgBanks = 16
              ChrBanks = 32
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (16 * 0x4000)
          ChrRom = Array.zeroCreate<byte> (256 * 0x400)
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus =
        Bus.create cart (Mapper.create cart |> Option.get) (PpuState.create ()) (PpuBus(cart.ChrRom, Vertical))

    let bus = Bus.write bus 0x800Bus latch
    let bus = Bus.write bus 0x800Cus 0uy
    let bus = Bus.write bus 0x800Aus 1uy
    bus.Mapper

[<Fact>]
let ``まだ進めていない分を抱えたまま、毎サイクル動く mapper に差し替えると、次の読みから毎サイクルの道と同じに刻む`` () =
    let run (deferred: bool) (peekIrq: bool) =
        let bus = newBus deferred
        idle bus 300
        bus.Mapper <- bandaiWithIrq 20uy

        if peekIrq then
            Bus.irqVisible bus |> ignore

        let seen = System.Text.StringBuilder()

        for _ in 1..40 do
            idle bus 1
            seen.Append(if Bus.irqVisible bus then '1' else '0') |> ignore

        seen.ToString()

    for peekIrq in [ false; true ] do
        let fast = run true peekIrq
        Assert.Contains("1", fast)
        Assert.Equal(run false peekIrq, fast)

[<Fact>]
let ``まだ進めていない分を抱えたまま後回しをやめると、次の読みから毎サイクル進める`` () =
    for stopPpu in [ true; false ] do
        let bus = newBus true
        idle bus 300

        if stopPpu then
            bus.PpuDeferred <- false
        else
            bus.ApuDeferred <- false

        let before = bus.Lag
        idle bus 1
        Assert.True(bus.Lag = 0 || bus.Lag < before, $"stopPpu={stopPpu} Lag {before} -> {bus.Lag}")

let private settleStep (bus: BusState) (cycles: int) : unit =
    let bus = Bus.beginCpuStep bus 0x8000us false
    Bus.endCpuStep bus cycles |> ignore

[<Fact>]
let ``毎サイクル動く mapper に差し替えたあと、命令の余りのサイクルも毎サイクルの道と同じに刻む`` () =
    let run (deferred: bool) (lead: int) =
        let bus = newBus deferred
        idle bus lead
        bus.Mapper <- bandaiWithIrq 20uy
        let seen = System.Text.StringBuilder()

        for _ in 1..14 do
            settleStep bus 3
            seen.Append(if Bus.irqVisible bus then '1' else '0') |> ignore

        seen.ToString()

    for lead in 300..310 do
        let fast = run true lead
        Assert.Contains("1", fast)
        Assert.Equal(run false lead, fast)

[<Fact>]
let ``後回しをやめたあと、命令の余りのサイクルも毎サイクル進める`` () =
    for stopPpu in [ true; false ] do
        let mutable held = 0

        for lead in 300..310 do
            let bus = newBus true
            idle bus lead

            if stopPpu then
                bus.PpuDeferred <- false
            else
                bus.ApuDeferred <- false

            let before = bus.Lag
            settleStep bus 3

            if before > 0 then
                held <- held + 1

            Assert.True(bus.Lag = 0 || bus.Lag < before, $"stopPpu={stopPpu} Lag {before} -> {bus.Lag}")

        Assert.True(held > 0, $"stopPpu={stopPpu}: 溜めた分が 1 度も無い")

[<Fact>]
let ``RAM に書きながら VBlank をまたいでも、NMI の線とアクセスの数が毎サイクルの道と同じに動き、書いた値が残る`` () =
    let slow = newBus false
    let fast = newBus true
    Bus.write slow 0x2000us 0x80uy |> ignore
    Bus.write fast 0x2000us 0x80uy |> ignore
    let mutable rose = -1

    for n in 1 .. vblankCycle + 10 do
        let v = byte n
        Bus.write slow 0x0010us v |> ignore
        Bus.write fast 0x0810us v |> ignore
        let a = Bus.consumeNmiPending slow

        Assert.Equal(
            $"{n} {a} {slow.Sync.BusAccessCount}",
            $"{n} {Bus.consumeNmiPending fast} {fast.Sync.BusAccessCount}"
        )

        let _, r = Bus.read fast 0x0010us
        Bus.read slow 0x0010us |> ignore
        Assert.Equal(v, r)

        if a && rose < 0 then
            rose <- n

    Assert.True(rose > 0)
    Assert.True(fast.PpuPending + fast.Lag > 0)

let private dmaAt (line: int) : int * int =
    let prepare (bus: BusState) =
        for i in 0..255 do
            Bus.write bus (0x0300us + uint16 i) 0x00uy |> ignore
            Bus.write bus (0x0200us + uint16 i) 0xE3uy |> ignore

        Bus.write bus 0x4014us 0x03uy |> ignore
        Bus.write bus 0x2001us 0x18uy |> ignore

    let slow = newBus false
    let fast = newBus true
    prepare slow
    prepare fast

    while slow.Ppu.Scanline <> line do
        idle slow 1
        idle fast 1

    Bus.write slow 0x4014us 0x02uy |> ignore
    Bus.write fast 0x4014us 0x02uy |> ignore
    Assert.Equal<byte[]>(slow.Ppu.Oam, fast.Ppu.Oam)
    Assert.Equal(slow.Ppu.OamAddr, fast.Ppu.OamAddr)

    let written (bus: BusState) =
        bus.Ppu.Oam |> Array.filter (fun b -> b = 0xE3uy) |> Array.length

    written slow, written fast

[<Theory>]
[<InlineData(30, 0)>]
[<InlineData(80, 0)>]
[<InlineData(150, 0)>]
[<InlineData(241, 256)>]
[<InlineData(254, 256)>]
[<InlineData(255, 256)>]
[<InlineData(256, 256)>]
let ``OAM DMA は、描画中なら OAM を変えず、VBlank の中なら 256 バイトとも入る`` (line: int, expected: int) =
    let slow, fast = dmaAt line
    Assert.Equal(expected, slow)
    Assert.Equal(expected, fast)

[<Theory>]
[<InlineData(237)>]
[<InlineData(258)>]
[<InlineData(259)>]
let ``描画の境目をまたぐ OAM DMA は、描画していないあいだの分だけ OAM に入る`` (line: int) =
    let slow, fast = dmaAt line
    Assert.InRange(slow, 1, 255)
    Assert.Equal(slow, fast)
