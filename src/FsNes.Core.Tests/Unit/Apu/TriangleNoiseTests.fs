module FsNes.Core.Tests.Unit.Apu.TriangleNoiseTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// 出典: https://www.nesdev.org/wiki/APU_Triangle / https://www.nesdev.org/wiki/APU_Noise

[<Fact>]
let ``triangle sequence は step 0 で 15、step 16 で 0 を出力する`` () =
    let s =
        { (TriangleChannel.initial ()) with
            TimerPeriod = 8 }

    TriangleChannel.output { s with SequenceStep = 0 } |> should equal 15
    TriangleChannel.output { s with SequenceStep = 15 } |> should equal 0
    TriangleChannel.output { s with SequenceStep = 16 } |> should equal 0
    TriangleChannel.output { s with SequenceStep = 31 } |> should equal 15

[<Fact>]
let ``triangle は timer period が 2 未満のときミュートする`` () =
    let s =
        { (TriangleChannel.initial ()) with
            TimerPeriod = 1
            SequenceStep = 0 }

    TriangleChannel.output s |> should equal 0

[<Fact>]
let ``triangle は length と linear が非ゼロのときのみ step を進める`` () =
    let active =
        { (TriangleChannel.initial ()) with
            TimerPeriod = 0
            TimerValue = 0
            LengthCounter = 5
            LinearCounter = 5
            SequenceStep = 0 }

    (TriangleChannel.clockTimer active).SequenceStep |> should equal 1

    // その場で書き換わるので、入力は作り直す
    let frozen =
        { (TriangleChannel.initial ()) with
            TimerPeriod = 0
            TimerValue = 0
            LengthCounter = 5
            LinearCounter = 0
            SequenceStep = 0 }

    (TriangleChannel.clockTimer frozen).SequenceStep |> should equal 0

[<Fact>]
let ``triangle linear counter は control がクリアのときリロードしてからフラグをクリアする`` () =
    let s =
        { (TriangleChannel.initial ()) with
            LinearReload = true
            LinearReloadValue = 7
            LengthHalt = false } // 制御フラグ clear

    let s' = TriangleChannel.clockLinear s
    s'.LinearCounter |> should equal 7
    s'.LinearReload |> should equal false // 制御フラグ clear でリロードフラグもクリア

[<Fact>]
let ``triangle linear counter は control がセットのとき reload フラグを保持する`` () =
    let s =
        { (TriangleChannel.initial ()) with
            LinearReload = true
            LinearReloadValue = 7
            LengthHalt = true } // 制御フラグ set

    (TriangleChannel.clockLinear s).LinearReload |> should equal true

[<Fact>]
let ``noise LFSR mode 0 は bit0 xor bit1 をフィードバックする`` () =
    // Shift=0x40（bit6=1, bit1=0, bit0=0）。mode0: tap=bit1=0, fb=0 → shift'=0x20
    let s =
        { (NoiseChannel.initial ()) with
            Shift = 0x40
            TimerValue = 0
            TimerPeriod = 0
            Mode1 = false }

    NoiseChannel.shift (NoiseChannel.clockTimer s) |> should equal 0x20

[<Fact>]
let ``noise LFSR mode 1 は bit0 xor bit6 をフィードバックする`` () =
    // Shift=0x40（bit6=1）。mode1: tap=bit6=1, fb=0^1=1 → shift'=0x20 | 0x4000
    let s =
        { (NoiseChannel.initial ()) with
            Shift = 0x40
            TimerValue = 0
            TimerPeriod = 0
            Mode1 = true }

    NoiseChannel.shift (NoiseChannel.clockTimer s) |> should equal (0x20 ||| 0x4000)

[<Fact>]
let ``noise period table は 400E 経由で index をマップする`` () =
    let s0 = NoiseChannel.write (NoiseChannel.initial ()) 2 0x00uy // index 0 → 4
    s0.TimerPeriod |> should equal 4
    s0.Mode1 |> should equal false

    let s1 = NoiseChannel.write (NoiseChannel.initial ()) 2 0x8Fuy // bit7=mode1, index 15 → 4068
    s1.TimerPeriod |> should equal 4068
    s1.Mode1 |> should equal true

let private noiseWith (value: byte) =
    let apu = Apu.initial ()
    Apu.writeRegister apu 0x400Eus value |> ignore
    apu

let private cyclesToNextShift (apu: ApuState) =
    let before = NoiseChannel.shift apu.Noise
    let mutable n = 0

    while NoiseChannel.shift apu.Noise = before do
        Apu.tickCpuCycle apu 0 |> ignore
        n <- n + 1

    n

[<Fact>]
let ``noise は表の値の CPU サイクルごとに 1 回シフトする`` () =
    let expected =
        [ 4; 8; 16; 32; 64; 96; 128; 160; 202; 254; 380; 508; 762; 1016; 2034; 4068 ]

    let actual =
        [ for i in 0..15 do
              let apu = noiseWith (byte i)
              cyclesToNextShift apu |> ignore
              yield cyclesToNextShift apu ]

    actual |> should equal expected

[<Theory>]
[<InlineData(0x82, 1202.8)>]
let ``93 段の noise の高さは nesdev の表と実機の録音に合う`` (value: int, hz: float) =
    let apu = noiseWith (byte value)
    cyclesToNextShift apu |> ignore
    let start = NoiseChannel.shift apu.Noise
    let mutable cycles = cyclesToNextShift apu

    while NoiseChannel.shift apu.Noise <> start do
        cycles <- cycles + cyclesToNextShift apu

    1789773.0 / float cycles |> should (equalWithin 0.1) hz

[<Fact>]
let ``noise をまとめて進めても、1 つずつ進めたときと同じになる`` () =
    for value in 0..15 do
        for mode in [ 0x00; 0x80 ] do
            for clocks in [ 1; 2; 7; 20; 27; 28; 29; 137; 5000 ] do
                let many = NoiseChannel.write (NoiseChannel.initial ()) 2 (byte (value ||| mode))
                let one = NoiseChannel.write (NoiseChannel.initial ()) 2 (byte (value ||| mode))

                for _ in 1..50 do
                    NoiseChannel.clockTimerMany many clocks

                    for _ in 1..clocks do
                        NoiseChannel.clockTimer one |> ignore

                    (NoiseChannel.shift many, many.TimerValue)
                    |> should equal (NoiseChannel.shift one, one.TimerValue)

[<Fact>]
let ``noise をまとめて進めたあとにモードを変えても、1 つずつ進めたときと同じになる`` () =
    for clocks in [ 1; 3; 29; 137 ] do
        for first in [ 0x00; 0x80 ] do
            let many = NoiseChannel.write (NoiseChannel.initial ()) 2 (byte first)
            let one = NoiseChannel.write (NoiseChannel.initial ()) 2 (byte first)

            for round in 1..20 do
                NoiseChannel.clockTimerMany many clocks

                for _ in 1..clocks do
                    NoiseChannel.clockTimer one |> ignore
                    NoiseChannel.shift one |> ignore

                let mode = if round % 2 = 0 then first else first ^^^ 0x80
                NoiseChannel.write many 2 (byte mode) |> ignore
                NoiseChannel.write one 2 (byte mode) |> ignore

            NoiseChannel.shift many |> should equal (NoiseChannel.shift one)

[<Fact>]
let ``noise の周期が 0 でも、まとめて進めて落ちない`` () =
    let s =
        { (NoiseChannel.initial ()) with
            TimerPeriod = 0 }

    NoiseChannel.clockTimerMany s 10
    s.TimerValue |> should equal 0

[<Fact>]
let ``noise は LFSR bit0 が 0 のときのみ volume を出力する`` () =
    let baseS =
        { (NoiseChannel.initial ()) with
            Enabled = true
            ConstantVolume = true
            Volume = 10
            LengthCounter = 1 }

    NoiseChannel.output { baseS with Shift = 0x02 } |> should equal 10
    NoiseChannel.output { baseS with Shift = 0x01 } |> should equal 0

[<Fact>]
let ``noise は length counter が 0 のときミュートする`` () =
    let s =
        { (NoiseChannel.initial ()) with
            Enabled = true
            ConstantVolume = true
            Volume = 10
            LengthCounter = 0
            Shift = 0x02 }

    NoiseChannel.output s |> should equal 0

[<Fact>]
let ``noise setEnabled false は length をクリアする`` () =
    let s =
        { (NoiseChannel.initial ()) with
            Enabled = true
            LengthCounter = 8 }

    (NoiseChannel.setEnabled s false).LengthCounter |> should equal 0
