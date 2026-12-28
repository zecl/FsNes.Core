module FsNes.Core.Tests.Unit.Bus.ApuCatchUpBusTests

open Xunit
open FsNes.Core.Apu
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
          PrgRom = Array.init 0x8000 (fun i -> byte (i * 37))
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus = Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
    bus.ApuDeferred <- deferred
    bus

let private traced (deferred: bool) : BusState * ResizeArray<string> =
    let bus = newBus deferred
    let log = ResizeArray<string>()

    bus.Tap.TraceDma(fun kind addr v ->
        let k =
            match kind with
            | Read -> "Read"
            | Write -> "Write"

        log.Add(
            string bus.Ppu.Scanline
            + ":"
            + string bus.Ppu.Cycle
            + " "
            + k
            + " $"
            + addr.ToString "X4"
            + "="
            + v.ToString "X2"
        ))

    bus, log

let private apuText (s: ApuState) : string =
    sprintf
        "%A|%A|%A|%A|%A|%A|%b|%b|%b|%d|%d|%d"
        s.FrameCounter
        s.Pulse1
        s.Pulse2
        s.Triangle
        (let copy = { s.Noise with Shift = s.Noise.Shift }
         NoiseChannel.settle copy
         copy)
        s.Dmc
        s.EvenCycle
        s.FrameIrq
        s.FrameIrqClear
        s.SampleAcc
        s.PcmWrite
        s.PcmCount

[<NoComparison; NoEquality>]
type private Pair =
    { mutable Slow: BusState
      mutable Fast: BusState
      SlowDma: ResizeArray<string>
      FastDma: ResizeArray<string>
      Name: string
      mutable Cycle: int }

let private pair (name: string) : Pair =
    let slow, slowDma = traced false
    let fast, fastDma = traced true

    { Slow = slow
      Fast = fast
      SlowDma = slowDma
      FastDma = fastDma
      Name = name
      Cycle = 0 }

let private check (p: Pair) (what: string) : unit =
    let line (b: BusState) =
        $"irq={Bus.irqPolled b} ppu={b.Ppu.Scanline}:{b.Ppu.Cycle}"

    let a = line p.Slow
    let b = line p.Fast

    if a <> b then
        failwith $"{p.Name}: {p.Cycle} 回目の口（{what}）の後で食い違った。毎サイクル [{a}] / 追いつき [{b}]"

let private read (p: Pair) (addr: uint16) : unit =
    let s, v1 = Bus.read p.Slow addr
    let f, v2 = Bus.read p.Fast addr
    p.Slow <- s
    p.Fast <- f
    p.Cycle <- p.Cycle + 1

    if v1 <> v2 then
        failwith $"{p.Name}: {p.Cycle} 回目の口で ${addr:X4} の読みが {v1:X2} / {v2:X2}"

    check p $"read ${addr:X4}"

let private write (p: Pair) (addr: uint16) (value: byte) : unit =
    p.Slow <- Bus.write p.Slow addr value
    p.Fast <- Bus.write p.Fast addr value
    p.Cycle <- p.Cycle + 1
    check p $"write ${addr:X4}"

let private idle (p: Pair) (n: int) : unit =
    for _ in 1..n do
        read p 0x0000us

let private finish (p: Pair) : unit =
    let a = apuText p.Slow.Apu
    let b = apuText p.Fast.Apu
    Assert.True((a = b), $"{p.Name}: 最後の APU の状態が食い違った")

    let n = min p.SlowDma.Count p.FastDma.Count

    for i in 0 .. n - 1 do
        if p.SlowDma.[i] <> p.FastDma.[i] then
            failwith $"{p.Name}: DMA の中の {i} 番目の読み書きが食い違った。毎サイクル [{p.SlowDma.[i]}] / 追いつき [{p.FastDma.[i]}]"

    Assert.True(p.SlowDma.Count = p.FastDma.Count, $"{p.Name}: DMA の中の読み書きの数が {p.SlowDma.Count} / {p.FastDma.Count}")

[<Fact>]
let ``フレーム IRQ の境目の前後で 4015 を読んでも、毎サイクルの道と同じ`` () =
    for mode in [ 0x00uy; 0x40uy ] do
        for lead in 29818..29838 do
            let p = pair $"4017={mode:X2} lead={lead}"
            write p 0x4017us mode
            idle p lead
            read p 0x4015us
            idle p 3
            read p 0x4015us
            finish p

[<Fact>]
let ``フレーム IRQ の境目の前後で 4017 を書いても、毎サイクルの道と同じ`` () =
    for value in [ 0x00uy; 0x40uy; 0x80uy; 0xC0uy ] do
        for lead in 29820..29836 do
            let p = pair $"4017 に {value:X2} lead={lead}"
            write p 0x4017us 0x00uy
            idle p lead
            write p 0x4017us value
            idle p 12
            read p 0x4015us
            idle p 29840
            read p 0x4015us
            finish p

[<Fact>]
let ``DMC の要求と OAM DMA が重なっても、毎サイクルの道と同じ`` () =
    for rate in [ 0x0Fuy; 0x8Euy; 0x4Fuy ] do
        for lead in 0..130 do
            let p = pair $"4010={rate:X2} lead={lead}"
            write p 0x4010us rate
            write p 0x4012us 0x00uy
            write p 0x4013us 0x01uy
            write p 0x4015us 0x10uy
            idle p lead
            write p 0x4014us 0x02uy
            idle p 40
            read p 0x4015us
            write p 0x4014us 0x03uy
            idle p 300
            read p 0x4015us
            finish p
            Assert.True(p.SlowDma.Exists(fun l -> l.Contains "Read $C"), $"{p.Name}: DMC がバイトを取りに行かなかった")

let private pairUntimed (name: string) : Pair =
    let plain (deferred: bool) =
        let bus = newBus deferred
        let log = ResizeArray<string>()

        bus.Tap.TraceDma(fun kind addr v ->
            let k =
                match kind with
                | Read -> "Read"
                | Write -> "Write"

            log.Add(k + " $" + addr.ToString "X4" + "=" + v.ToString "X2"))

        bus, log

    let slow, slowDma = plain false
    let fast, fastDma = plain true

    { Slow = slow
      Fast = fast
      SlowDma = slowDma
      FastDma = fastDma
      Name = name
      Cycle = 0 }

[<Fact>]
let ``OAM DMA の中で PPU を読まなくても、DMC の読みの位置と APU は毎サイクルの道と同じ`` () =
    for rate in [ 0x0Fuy; 0x8Euy; 0x4Fuy ] do
        for lead in 0..130 do
            let p = pairUntimed $"4010={rate:X2} lead={lead}"
            write p 0x4010us rate
            write p 0x4012us 0x00uy
            write p 0x4013us 0x01uy
            write p 0x4015us 0x10uy
            idle p lead
            write p 0x4014us 0x02uy
            idle p 40
            read p 0x4015us
            write p 0x4014us 0x03uy
            idle p 300
            read p 0x4015us
            finish p
            Assert.True(p.SlowDma.Exists(fun l -> l.Contains "Read $C"), $"{p.Name}: DMC がバイトを取りに行かなかった")

[<Fact>]
let ``DMC の IRQ が立つ時と消える時も、毎サイクルの道と同じ`` () =
    for rate in [ 0x8Euy; 0x8Fuy ] do
        for length in [ 0x00uy; 0x01uy ] do
            for lead in 0..7 do
                let p = pair $"4010={rate:X2} 4013={length:X2} lead={lead}"
                let mutable seen = false

                let watch n =
                    for _ in 1..n do
                        idle p 1
                        seen <- seen || Bus.irqPolled p.Slow

                write p 0x4017us 0x40uy
                write p 0x4010us rate
                write p 0x4012us 0x00uy
                write p 0x4013us length
                watch lead
                write p 0x4015us 0x10uy
                watch (if length = 0x00uy then 1000 else 12000)
                Assert.True(seen, $"{p.Name}: DMC の IRQ が立たなかった")
                write p 0x4015us 0x00uy
                watch 40
                finish p
