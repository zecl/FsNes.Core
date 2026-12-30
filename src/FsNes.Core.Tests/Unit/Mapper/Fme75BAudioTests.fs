module FsNes.Core.Tests.Unit.Mapper.Fme75BAudioTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// Sunsoft 5B の音源（mapper 69）。出典: https://www.nesdev.org/wiki/Sunsoft_5B_audio
// 矩形波の周波数は クロック / (32 × 周期)、エンベロープは 16 × 周期 ごとに 1 段（1.5 dB）、ノイズは 32 × 周期 ごとに 1 bit 進む。
// 4 bit の音量 v は、5 bit の段の 2v + 1 に当たる。

let private setReg (a: Fme75BAudio) (reg: int) (value: int) =
    a.Write(0xC000us, byte reg)
    a.Write(0xE000us, byte value)

let private soloA (a: Fme75BAudio) (volume: int) =
    setReg a 7 0x3E
    setReg a 8 volume

let private setPeriod (a: Fme75BAudio) (ch: int) (period: int) =
    setReg a (ch * 2) (period &&& 0xFF)
    setReg a (ch * 2 + 1) ((period >>> 8) &&& 0x0F)

let private cyclesUntilLevelChanges (a: Fme75BAudio) =
    let start = a.Level
    let mutable n = 0

    while a.Level = start && n < 1_000_000 do
        a.TickCpuCycle()
        n <- n + 1

    n

let private volumeOf (v: int) = Sunsoft5BDac.levels.[2 * v + 1]

let private full = volumeOf 15

let private tick (a: Fme75BAudio) (cycles: int) =
    for _ in 1..cycles do
        a.TickCpuCycle()

/// A だけ、矩形波もノイズも止めてエンベロープの大きさをそのまま出す
let private envelopeOnA (a: Fme75BAudio) (period: int) (shape: int) =
    setReg a 7 0x3F
    setReg a 8 0x10
    setReg a 11 (period &&& 0xFF)
    setReg a 12 (period >>> 8)
    setReg a 13 shape

/// A だけ、矩形波を止めてノイズを鳴らす
let private noiseOnA (a: Fme75BAudio) (period: int) =
    setReg a 7 0x37
    setReg a 6 period
    setReg a 8 15

[<Fact>]
let ``音量 0 は無音`` () =
    Sunsoft5BDac.levels.[0] |> should equal 0
    Sunsoft5BDac.levels.[1] |> should equal 0

[<Fact>]
let ``大きさは 32 段で、1 段下がるごとに 1.5 dB 下がる（整数に丸めて 0.5 以内）`` () =
    Sunsoft5BDac.levels.Length |> should equal 32

    for step in 2..31 do
        let expected = float full * 10.0 ** (-(float (31 - step) * 1.5) / 20.0)

        abs (float Sunsoft5BDac.levels.[step] - expected)
        |> should be (lessThanOrEqualTo 0.5)

[<Fact>]
let ``音量は単調に増える`` () =
    for step in 1..31 do
        Sunsoft5BDac.levels.[step]
        |> should be (greaterThanOrEqualTo Sunsoft5BDac.levels.[step - 1])

[<Fact>]
let ``電源を入れた直後の矩形波は上にいて、鳴らしたチャンネルの音量を出す`` () =
    let a = Fme75BAudio()
    soloA a 15
    a.Level |> should equal full

[<Fact>]
let ``ミキサーの bit が 1 のチャンネルは矩形波を止め、音量のまま一定に出す`` () =
    let a = Fme75BAudio()
    setReg a 7 0x3F
    setReg a 8 15
    setPeriod a 0 1

    for _ in 1..1000 do
        a.TickCpuCycle()
        a.Level |> should equal full

[<Fact>]
let ``3 つのチャンネルは足し合わせる`` () =
    let a = Fme75BAudio()
    setReg a 7 0x38
    setReg a 8 15
    setReg a 9 8
    setReg a 10 1

    a.Level |> should equal (full + volumeOf 8 + volumeOf 1)

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(0x100)>]
[<InlineData(0xFFF)>]
let ``半周期は 16 × 周期 の CPU クロック`` (period: int) =
    let a = Fme75BAudio()
    soloA a 15
    setPeriod a 0 period
    cyclesUntilLevelChanges a |> should equal (16 * period)
    cyclesUntilLevelChanges a |> should equal (16 * period)

[<Fact>]
let ``周期 0 は周期 1 と同じ`` () =
    let a = Fme75BAudio()
    soloA a 15
    setPeriod a 0 0
    cyclesUntilLevelChanges a |> should equal 16

[<Fact>]
let ``周期の上位は 4 bit だけを使う`` () =
    let a = Fme75BAudio()
    soloA a 15
    setReg a 0 0x01
    setReg a 1 0xF0
    cyclesUntilLevelChanges a |> should equal 16

let private down = [ 31..-1..0 ]
let private up = [ 0..31 ]
let private rest (step: int) = List.replicate 32 step

// 形ごとの、最初の 96 段。仕様の表の絵のとおり
let private shapes: (int list * int list) list =
    [ [ 0x0; 0x1; 0x2; 0x3; 0x9 ], down @ rest 0 @ rest 0
      [ 0x4; 0x5; 0x6; 0x7; 0xF ], up @ rest 0 @ rest 0
      [ 0x8 ], down @ down @ down
      [ 0xA ], down @ up @ down
      [ 0xB ], down @ rest 31 @ rest 31
      [ 0xC ], up @ up @ up
      [ 0xD ], up @ rest 31 @ rest 31
      [ 0xE ], up @ down @ up ]

[<Fact>]
let ``エンベロープの 16 の形は、仕様の表のとおりに動く`` () =
    (shapes |> List.collect fst |> List.sort) |> should equal [ 0..15 ]

    for numbers, steps in shapes do
        for shape in numbers do
            let a = Fme75BAudio()
            envelopeOnA a 1 shape

            for step in steps do
                Assert.Equal((shape, Sunsoft5BDac.levels.[step]), (shape, a.Level))
                tick a 16

[<Theory>]
[<InlineData(0, 1)>]
[<InlineData(1, 1)>]
[<InlineData(2, 2)>]
[<InlineData(0x123, 0x123)>]
let ``エンベロープの 1 段は 16 × 周期 の CPU クロックで、周期 0 は 1 と同じ`` (period: int, expected: int) =
    let a = Fme75BAudio()
    envelopeOnA a period 0x8
    cyclesUntilLevelChanges a |> should equal (16 * expected)
    cyclesUntilLevelChanges a |> should equal (16 * expected)

[<Fact>]
let ``$0D に書くと、同じ形でもエンベロープが頭から始まる`` () =
    let a = Fme75BAudio()
    envelopeOnA a 1 0x9
    tick a (16 * 40)
    a.Level |> should equal 0
    setReg a 13 0x9
    a.Level |> should equal full

[<Fact>]
let ``エンベロープの bit が無いチャンネルは、自分の音量のまま`` () =
    let a = Fme75BAudio()
    envelopeOnA a 1 0x9
    setReg a 9 8
    a.Level |> should equal (full + volumeOf 8)
    tick a (16 * 40)
    a.Level |> should equal (volumeOf 8)

[<Theory>]
[<InlineData(0, 1)>]
[<InlineData(1, 1)>]
[<InlineData(2, 2)>]
[<InlineData(31, 31)>]
let ``ノイズは 32 × 周期 の CPU クロックごとに 1 bit 進み、17 bit の並びになる`` (period: int, expected: int) =
    let a = Fme75BAudio()
    noiseOnA a period
    // タップは 16 と 13。右へ送る書き方では bit0 と bit3 の XOR が上から入る
    let mutable bits = 1

    for _ in 1..200 do
        a.Level |> should equal (if bits &&& 1 = 1 then full else 0)
        tick a (32 * expected - 1)
        a.Level |> should equal (if bits &&& 1 = 1 then full else 0)
        tick a 1
        bits <- (bits >>> 1) ||| (((bits ^^^ (bits >>> 3)) &&& 1) <<< 16)

[<Fact>]
let ``ノイズの並びは 131071 bit でひと回りする`` () =
    let a = Fme75BAudio()
    noiseOnA a 1
    let start = a.Wave() |> Array.length
    start |> should equal 0
    let mutable n = 0

    while n = 0 || a.Wave().Length > 0 && n < 200_000 do
        tick a 32
        n <- n + 1

    n |> should equal 131071

[<Fact>]
let ``矩形波とノイズを両方つなぐと、両方が上のときだけ鳴る`` () =
    let tone, noise, both = Fme75BAudio(), Fme75BAudio(), Fme75BAudio()

    for a, mixer in [ tone, 0x3E; noise, 0x37; both, 0x36 ] do
        setReg a 7 mixer
        setReg a 6 1
        setReg a 8 15
        setPeriod a 0 3

    let mutable split = false

    for _ in 1..5000 do
        both.Level |> should equal (min tone.Level noise.Level)
        split <- split || tone.Level <> noise.Level

        for a in [ tone; noise; both ] do
            a.TickCpuCycle()

    split |> should equal true

[<Fact>]
let ``電源を入れた直後はセーブに足す欄が空で、ノイズを止めていても位相は進んで欄に残る`` () =
    let a = Fme75BAudio()
    a.Wave() |> should equal Array.empty<int>
    setReg a 7 0x38
    setReg a 8 15
    setPeriod a 0 5
    tick a 5000
    a.Wave().Length |> should equal 4

[<Fact>]
let ``音量 0 やミキサーで止めたあいだもノイズは進み、戻すと止めなかった側と同じ音になる`` () =
    let heard, quiet, unmixed, saved =
        Fme75BAudio(), Fme75BAudio(), Fme75BAudio(), Fme75BAudio()

    for a in [ heard; quiet; unmixed ] do
        noiseOnA a 1

    setReg quiet 8 0
    setReg unmixed 7 0x3F

    for a in [ heard; quiet; unmixed ] do
        tick a (32 * 7 + 5)

    saved.Restore(quiet.FullSnapshot())
    saved.RestoreWave(quiet.Wave())

    for a in [ heard; quiet; unmixed; saved ] do
        tick a (32 * 5)

    setReg quiet 8 15
    setReg saved 8 15
    setReg unmixed 7 0x37

    let mutable split = false

    for _ in 1..5000 do
        quiet.Level |> should equal heard.Level
        unmixed.Level |> should equal heard.Level
        saved.Level |> should equal heard.Level
        split <- split || heard.Level <> full

        for a in [ heard; quiet; unmixed; saved ] do
            a.TickCpuCycle()

    split |> should equal true

[<Fact>]
let ``ノイズとエンベロープは、途中のセーブから同じ音で続く`` () =
    let a = Fme75BAudio()
    setReg a 7 0x2F
    setReg a 6 3
    setReg a 8 0x10
    setReg a 9 0x10
    setReg a 11 2
    setReg a 13 0xE
    tick a 12345
    a.Wave().Length |> should equal 4

    let b = Fme75BAudio()
    b.Restore(a.FullSnapshot())
    b.RestoreWave(a.Wave())
    b.Wave() |> should equal (a.Wave())

    for _ in 1..20000 do
        b.Level |> should equal a.Level
        a.TickCpuCycle()
        b.TickCpuCycle()

[<Fact>]
let ``$C000 の上の 4 bit が 0 でないあいだは $E000 への書き込みを捨てる`` () =
    let a = Fme75BAudio()
    soloA a 15
    a.Write(0xC000us, 0x18uy)
    a.Write(0xE000us, 0x00uy)
    a.Level |> should equal full
    a.Write(0xC000us, 0x08uy)
    a.Write(0xE000us, 0x00uy)
    a.Level |> should equal 0

[<Fact>]
let ``FullSnapshot から Restore すると同じ状態に戻る`` () =
    let a = Fme75BAudio()
    soloA a 12
    setPeriod a 0 5

    for _ in 1..37 do
        a.TickCpuCycle()

    let snap = a.FullSnapshot()
    let b = Fme75BAudio()
    b.Restore(snap)
    b.Level |> should equal a.Level
    b.FullSnapshot() |> should equal snap

    for _ in 1..500 do
        a.TickCpuCycle()
        b.TickCpuCycle()
        b.Level |> should equal a.Level

[<Fact>]
let ``Restore は渡した record の配列と共有しない`` () =
    let a = Fme75BAudio()
    soloA a 15
    let snap = a.FullSnapshot()
    let b = Fme75BAudio()
    b.Restore(snap)
    setReg b 8 0
    snap.Registers.[8] |> should equal 15uy

[<Fact>]
let ``空の配列を Restore しても落ちず、長さは 16 と 3 のまま`` () =
    let a = Fme75BAudio()

    a.Restore
        { a.FullSnapshot() with
            Registers = [||]
            Tones = [||] }

    let s = a.FullSnapshot()
    s.Registers.Length |> should equal 16
    s.Tones.Length |> should equal 3

[<Fact>]
let ``Advance: まとめて進めた結果が、1 サイクルずつ回した結果と同じ`` () =
    let rnd = System.Random(5150)

    let small () =
        match rnd.Next 3 with
        | 0 -> rnd.Next 3
        | 1 -> rnd.Next 40
        | _ -> rnd.Next 256

    for trial in 1..200 do
        let a = Fme75BAudio()
        let b = Fme75BAudio()

        let write reg value =
            setReg a reg value
            setReg b reg value

        let shuffle () =
            for reg in 0..5 do
                write reg (if reg % 2 = 0 then small () else rnd.Next 2)

            write 6 (rnd.Next 32)
            write 7 (rnd.Next 64)

            for reg in 8..10 do
                write reg (if rnd.Next 3 = 0 then 0x10 else rnd.Next 16)

            write 11 (small ())
            write 12 (if rnd.Next 4 = 0 then rnd.Next 4 else 0)
            write 13 (rnd.Next 16)

        shuffle ()

        for chunk in 1..6 do
            let n =
                match rnd.Next 3 with
                | 0 -> rnd.Next 20
                | 1 -> rnd.Next 600
                | _ -> rnd.Next 40000

            for _ in 1..n do
                a.TickCpuCycle()

            b.Advance n

            Assert.Equal(
                $"#{trial}.{chunk} n={n} {a.Level} {a.FullSnapshot()}",
                $"#{trial}.{chunk} n={n} {b.Level} {b.FullSnapshot()}"
            )

            if rnd.Next 3 = 0 then
                shuffle ()

        for i in 1..4000 do
            a.TickCpuCycle()
            b.TickCpuCycle()
            Assert.Equal($"#{trial} +{i} {a.Level}", $"#{trial} +{i} {b.Level}")

[<Fact>]
let ``AdvanceThrough: 印の時刻ごとの音量と進んだあとの状態が、1 サイクルずつ回した結果と同じ`` () =
    let rnd = System.Random(6969)

    let small () =
        match rnd.Next 3 with
        | 0 -> rnd.Next 3
        | 1 -> rnd.Next 40
        | _ -> rnd.Next 256

    for trial in 1..600 do
        let slow = Fme75BAudio()
        let fast = Fme75BAudio()

        let write reg value =
            setReg slow reg value
            setReg fast reg value

        for chunk in 1..8 do
            if chunk = 1 || rnd.Next 2 = 0 then
                for reg in 0..5 do
                    write reg (if reg % 2 = 0 then small () else rnd.Next 2)

                write 6 (rnd.Next 32)
                write 7 (rnd.Next 64)

                for reg in 8..10 do
                    write
                        reg
                        (match rnd.Next 4 with
                         | 0 -> 0x10
                         | 1 -> 0
                         | _ -> rnd.Next 16)

                write 11 (small ())
                write 12 (if rnd.Next 4 = 0 then rnd.Next 4 else 0)

                if rnd.Next 2 = 0 then
                    write 13 (rnd.Next 16)

            let cycles = 1 + rnd.Next(if rnd.Next 2 = 0 then 200 else 9000)
            let gap = if rnd.Next 3 = 0 then 1 else 41
            let from = rnd.Next 3
            let marks = ResizeArray [ for i in 1..from -> -i ]
            let mutable at = 1 + rnd.Next gap

            while at <= cycles do
                marks.Add at
                at <- at + max 1 (gap - rnd.Next 2)

            let upto = marks.Count
            marks.Add 777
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

            Assert.Equal(
                $"#{trial}.{chunk} n={cycles} {slow.Level} {slow.FullSnapshot()}",
                $"#{trial}.{chunk} n={cycles} {fast.Level} {fast.FullSnapshot()}"
            )

            Assert.Equal<int[]>(slow.Wave(), fast.Wave())
