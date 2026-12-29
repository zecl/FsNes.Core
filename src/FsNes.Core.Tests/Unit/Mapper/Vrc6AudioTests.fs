module FsNes.Core.Tests.Unit.Mapper.Vrc6AudioTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// Write の 1 つ目は音源（0=pulse1 $9xxx / 1=pulse2 $Axxx / 2=saw $Bxxx）、2 つ目はレジスタの番号。出典: NESdev VRC6_audio

[<Fact>]
let ``pulse1 DC mode (M=1) は duty 無視で常時 volume を出す`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x9Fuy) // $9000 = 1001_1111: M=1 / duty=1 / volume=15
    a.Write(0, 2, 0x80uy) // $9002 = enable(bit7) / period hi=0
    a.Level |> should equal 15

[<Fact>]
let ``pulse1 M=0 は 16-step duty 矩形波を出す (duty=1→step0,1 で High)`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x1Auy) // $9000 = 0001_1010: M=0 / duty=1 / volume=10
    a.Write(0, 1, 0x00uy) // period lo=0
    a.Write(0, 2, 0x80uy) // enable / period hi=0（effPeriod=0→毎サイクル step++）
    a.Level |> should equal 10 // step0 ≤ duty1 → High
    a.TickCpuCycle()
    a.Level |> should equal 10 // step1 ≤ duty1 → High
    a.TickCpuCycle()
    a.Level |> should equal 0 // step2 > duty1 → Low

[<Fact>]
let ``pulse1 enable=0 は出力 0 かつ step を reset する`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x1Auy) // M=0 duty=1 volume=10
    a.Write(0, 2, 0x80uy) // enable
    a.TickCpuCycle() // step1
    a.Write(0, 2, 0x00uy) // enable=0 → 出力0 + step reset
    a.Level |> should equal 0

[<Fact>]
let ``pulse2 は group1 で独立に動く`` () =
    let a = Vrc6Audio()
    a.Write(1, 0, 0x8Cuy) // $A000: M=1 duty=0 volume=12
    a.Write(1, 2, 0x80uy) // enable
    a.Level |> should equal 12

[<Fact>]
let ``saw は 2 サイクルに 1 clock で rate を accumulate し上位5bit を出す`` () =
    let a = Vrc6Audio()
    a.Write(2, 0, 0x10uy) // $B000 rate=16
    a.Write(2, 1, 0x00uy) // period lo=0
    a.Write(2, 2, 0x80uy) // enable / period hi=0
    a.Level |> should equal 0 // accum=0 → 0>>3=0
    a.TickCpuCycle() // sawHalf→true: accum=16
    a.Level |> should equal 2 // 16>>3=2
    a.TickCpuCycle() // sawHalf→false: skip（14 分周＝2 サイクルに 1 clock）
    a.Level |> should equal 2
    a.TickCpuCycle() // sawHalf→true: accum=32
    a.Level |> should equal 4 // 32>>3=4

[<Fact>]
let ``saw は 7 clock 目で accumulator を reset する`` () =
    let a = Vrc6Audio()
    a.Write(2, 0, 0x08uy) // rate=8
    a.Write(2, 2, 0x80uy) // enable / period=0
    // 2 tick で 1 clock。6 加算後 7 clock 目で reset。
    for _ in 1..12 do
        a.TickCpuCycle() // 6 clock: accum = 8*6 = 48

    a.Level |> should equal 6 // 48>>3=6
    a.TickCpuCycle()
    a.TickCpuCycle() // 7 clock目: reset → accum=0
    a.Level |> should equal 0

[<Fact>]
let ``saw enable=0 は accumulator を 0 に reset する`` () =
    let a = Vrc6Audio()
    a.Write(2, 0, 0x10uy)
    a.Write(2, 2, 0x80uy)
    a.TickCpuCycle() // accum=16
    a.Write(2, 2, 0x00uy) // enable=0 → accum reset
    a.Level |> should equal 0

[<Fact>]
let ``halt (bit0) は全 oscillator の位相を止める`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x1Auy) // pulse1 M=0 duty=1 volume=10
    a.Write(0, 2, 0x80uy) // enable
    a.Write(0, 3, 0x01uy) // $9003 halt=1
    let before = a.Level
    a.TickCpuCycle()
    a.TickCpuCycle()
    a.Level |> should equal before // halt 中は step 進まず＝出力不変

[<Fact>]
let ``freq-shift (bit1=16x) は period を右 4bit shift して速くする`` () =
    let slow = Vrc6Audio()
    slow.Write(0, 0, 0x1Auy) // duty=1 volume=10
    slow.Write(0, 1, 0x10uy) // period lo=0x10
    slow.Write(0, 2, 0x80uy) // enable / period hi=0 → period=16
    let fast = Vrc6Audio()
    fast.Write(0, 0, 0x1Auy)
    fast.Write(0, 1, 0x10uy)
    fast.Write(0, 2, 0x80uy)
    fast.Write(0, 3, 0x02uy) // 16x → effPeriod = 16>>4 = 1
    // fast は effPeriod=1（2 サイクルで step++）・slow は effPeriod=16（17 サイクル）。
    for _ in 1..3 do
        fast.TickCpuCycle()
        slow.TickCpuCycle()

    slow.Level |> should equal 10
    fast.Level |> should equal 0

[<Fact>]
let ``Level は pulse1 + pulse2 + saw の線形和`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x8Fuy) // pulse1 DC volume=15
    a.Write(0, 2, 0x80uy)
    a.Write(1, 0, 0x88uy) // pulse2 DC volume=8
    a.Write(1, 2, 0x80uy)
    // saw は 0（未 enable）
    a.Level |> should equal 23 // 15 + 8 + 0

[<Fact>]
let ``FullSnapshot / Restore は往復する`` () =
    let a = Vrc6Audio()
    a.Write(0, 0, 0x9Fuy) // pulse1 DC volume=15
    a.Write(0, 2, 0x80uy)
    a.Write(2, 0, 0x10uy) // saw rate=16
    a.Write(2, 2, 0x80uy)
    a.TickCpuCycle()
    let snap = a.FullSnapshot()
    let b = Vrc6Audio()
    b.Restore(snap)
    b.Level |> should equal a.Level

[<Fact>]
let ``Advance: まとめて進めた結果が、1 サイクルずつ回した結果と同じ`` () =
    let rnd = System.Random(4242)

    let period () =
        match rnd.Next 3 with
        | 0 -> rnd.Next 4
        | 1 -> rnd.Next 40
        | _ -> rnd.Next 0x1000

    for trial in 1..500 do
        let p1 = period ()
        let p2 = period ()
        let sp = period ()

        let full: Vrc6AudioFull =
            { P1Enabled = rnd.Next 4 <> 0
              P1Mode = rnd.Next 4 = 0
              P1Duty = rnd.Next 8
              P1Volume = rnd.Next 16
              P1Period = p1
              P1Timer = rnd.Next(p1 + 1)
              P1Step = rnd.Next 16
              P2Enabled = rnd.Next 4 <> 0
              P2Mode = rnd.Next 4 = 0
              P2Duty = rnd.Next 8
              P2Volume = rnd.Next 16
              P2Period = p2
              P2Timer = rnd.Next(p2 + 1)
              P2Step = rnd.Next 16
              SawEnabled = rnd.Next 4 <> 0
              SawRate = rnd.Next 64
              SawPeriod = sp
              SawTimer = rnd.Next(sp + 1)
              SawAccum = rnd.Next 256
              SawStep = rnd.Next 7
              SawHalf = rnd.Next 2 = 0
              Halt = rnd.Next 8 = 0
              FreqShift = [| 0; 0; 4; 8 |].[rnd.Next 4] }

        let cycles = if rnd.Next 2 = 0 then rnd.Next 50 else rnd.Next 20000
        let a = Vrc6Audio()
        let b = Vrc6Audio()
        a.Restore full
        b.Restore full

        for _ in 1..cycles do
            a.TickCpuCycle()

        b.Advance cycles
        Assert.Equal($"#{trial} n={cycles} {a.FullSnapshot()}", $"#{trial} n={cycles} {b.FullSnapshot()}")
        Assert.Equal(a.Level, b.Level)

[<Fact>]
let ``AdvanceThrough: 印の時刻ごとの音量と進んだあとの状態が、1 サイクルずつ回した結果と同じ`` () =
    let rnd = System.Random(6262)

    let period () =
        match rnd.Next 3 with
        | 0 -> rnd.Next 4
        | 1 -> rnd.Next 40
        | _ -> rnd.Next 0x1000

    for trial in 1..1500 do
        let p1 = period ()
        let p2 = period ()
        let sp = period ()

        let full: Vrc6AudioFull =
            { P1Enabled = rnd.Next 4 <> 0
              P1Mode = rnd.Next 4 = 0
              P1Duty = rnd.Next 8
              P1Volume = rnd.Next 16
              P1Period = p1
              P1Timer = rnd.Next(p1 + 4) - 2
              P1Step = rnd.Next 16
              P2Enabled = rnd.Next 4 <> 0
              P2Mode = rnd.Next 4 = 0
              P2Duty = rnd.Next 8
              P2Volume = rnd.Next 16
              P2Period = p2
              P2Timer = rnd.Next(p2 + 4) - 2
              P2Step = rnd.Next 16
              SawEnabled = rnd.Next 4 <> 0
              SawRate = rnd.Next 64
              SawPeriod = sp
              SawTimer = rnd.Next(sp + 4) - 2
              SawAccum = rnd.Next 256
              SawStep = rnd.Next 7
              SawHalf = rnd.Next 2 = 0
              Halt = rnd.Next 8 = 0
              FreqShift = [| 0; 0; 4; 8 |].[rnd.Next 4] }

        let cycles =
            if rnd.Next 2 = 0 then
                1 + rnd.Next 90
            else
                1 + rnd.Next 9000

        let gap = if rnd.Next 3 = 0 then 1 else 41
        let from = rnd.Next 3
        let marks = ResizeArray [ for i in 1..from -> -i ]
        let mutable at = 1 + rnd.Next gap

        while at <= cycles do
            marks.Add at
            at <- at + max 1 (gap - rnd.Next 2)

        let upto = marks.Count
        marks.Add 777
        let slow = Vrc6Audio()
        let fast = Vrc6Audio()
        slow.Restore full
        fast.Restore full
        let expected = marks.ToArray()
        let mutable i = from

        for cycle in 1..cycles do
            slow.TickCpuCycle()

            if i < upto && marks.[i] = cycle then
                expected.[i] <- slow.Level * 7
                i <- i + 1

        let actual = marks.ToArray()
        fast.AdvanceThrough(cycles, 7, actual, from, upto)
        Assert.Equal<int[]>(expected, actual)
        Assert.Equal($"#{trial} n={cycles} {slow.FullSnapshot()}", $"#{trial} n={cycles} {fast.FullSnapshot()}")
