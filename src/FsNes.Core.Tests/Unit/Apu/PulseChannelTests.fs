module FsNes.Core.Tests.Unit.Apu.PulseChannelTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// 出典: https://www.nesdev.org/wiki/APU_Pulse

// 有効・定音量・長さ>0・周期>=8（スイープのミュートに当たらない）の状態
let private enabledPulse (duty: int) (volume: int) : PulseChannel.State =
    { PulseChannel.initial true with
        Enabled = true
        Duty = duty
        ConstantVolume = true
        Volume = volume
        LengthCounter = 1
        TimerPeriod = 8 }

// 8 ステップそれぞれの出力
let private dutyOutputs (s: PulseChannel.State) : int list =
    [ for step in 0..7 -> PulseChannel.output { s with DutyStep = step } ]

[<Fact>]
let ``duty 0（12.5%）は step 1 でのみ volume を出力する`` () =
    enabledPulse 0 15 |> dutyOutputs |> should equal [ 0; 15; 0; 0; 0; 0; 0; 0 ]

[<Fact>]
let ``duty 1（25%）は step 1-2 で volume を出力する`` () =
    enabledPulse 1 15 |> dutyOutputs |> should equal [ 0; 15; 15; 0; 0; 0; 0; 0 ]

[<Fact>]
let ``duty 2（50%）は step 1-4 で volume を出力する`` () =
    enabledPulse 2 15 |> dutyOutputs |> should equal [ 0; 15; 15; 15; 15; 0; 0; 0 ]

[<Fact>]
let ``duty 3（75%）は 25% の否定`` () =
    enabledPulse 3 15
    |> dutyOutputs
    |> should equal [ 15; 0; 0; 15; 15; 15; 15; 15 ]

[<Fact>]
let ``clockTimer は duty step を進め timer が 0 になったらリロードする`` () =
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 5
            TimerValue = 0
            DutyStep = 0 }

    let s' = PulseChannel.clockTimer s
    s'.DutyStep |> should equal 1
    s'.TimerValue |> should equal 5

    let s'' = PulseChannel.clockTimer s'
    s''.DutyStep |> should equal 1
    s''.TimerValue |> should equal 4

[<Fact>]
let ``duty step は 7 から 0 へラップする`` () =
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 0
            TimerValue = 0
            DutyStep = 7 }

    (PulseChannel.clockTimer s).DutyStep |> should equal 0

[<Fact>]
let ``timer period が 8 未満のとき出力をミュートする`` () =
    let s =
        { enabledPulse 2 15 with
            TimerPeriod = 4
            DutyStep = 1 } // duty2 step1 は本来 15

    PulseChannel.output s |> should equal 0

[<Fact>]
let ``length counter 0 は出力をミュートする`` () =
    let s =
        { enabledPulse 2 15 with
            LengthCounter = 0
            DutyStep = 1 }

    PulseChannel.output s |> should equal 0

[<Fact>]
let ``disabled な channel は出力をミュートする`` () =
    let s =
        { enabledPulse 2 15 with
            Enabled = false
            DutyStep = 1 }

    PulseChannel.output s |> should equal 0

[<Fact>]
let ``4003 書き込みは enabled のとき length counter をテーブルからロードする`` () =
    // index 1 (上位5bit=1) → テーブル値 254
    let s =
        { PulseChannel.initial true with
            Enabled = true }

    let s' = PulseChannel.write s 3 0b0000_1000uy
    s'.LengthCounter |> should equal 254

[<Fact>]
let ``length counter は channel が disabled の間ロードされない`` () =
    let s = PulseChannel.initial true // Enabled = false
    let s' = PulseChannel.write s 3 0b0000_1000uy
    s'.LengthCounter |> should equal 0

[<Fact>]
let ``clockLength はデクリメントし halt フラグがそれを止める`` () =
    let s =
        { PulseChannel.initial true with
            LengthCounter = 5 }

    (PulseChannel.clockLength s).LengthCounter |> should equal 4

    let halted =
        { PulseChannel.initial true with
            LengthCounter = 5
            LengthHalt = true }

    (PulseChannel.clockLength halted).LengthCounter |> should equal 5

[<Fact>]
let ``setEnabled false は length counter をクリアする`` () =
    let s =
        { PulseChannel.initial true with
            Enabled = true
            LengthCounter = 10 }

    (PulseChannel.setEnabled s false).LengthCounter |> should equal 0

[<Fact>]
let ``envelope start は decay を 15 に設定する`` () =
    let s =
        { PulseChannel.initial true with
            EnvelopeStart = true
            Volume = 3 }

    let s' = PulseChannel.clockEnvelope s
    s'.EnvelopeStart |> should equal false
    s'.EnvelopeDecay |> should equal 15
    s'.EnvelopeDivider |> should equal 3

[<Fact>]
let ``envelope は divider が 0 に達した後 decay する`` () =
    // start で decay=15, divider=0。divider が 0 なので、次の clock で decay=14
    let s =
        { PulseChannel.initial true with
            EnvelopeStart = true
            Volume = 0 }

    let s1 = PulseChannel.clockEnvelope s
    let s2 = PulseChannel.clockEnvelope s1
    s2.EnvelopeDecay |> should equal 14

[<Fact>]
let ``envelope は length halt（loop）がセットのときのみ 15 へループして戻る`` () =
    let s =
        { PulseChannel.initial true with
            EnvelopeStart = false
            EnvelopeDecay = 0
            EnvelopeDivider = 0
            Volume = 0
            LengthHalt = true }

    (PulseChannel.clockEnvelope s).EnvelopeDecay |> should equal 15

    // その場で書き換わるので、入力は作り直す
    let noLoop =
        { PulseChannel.initial true with
            EnvelopeStart = false
            EnvelopeDecay = 0
            EnvelopeDivider = 0
            Volume = 0
            LengthHalt = false }

    (PulseChannel.clockEnvelope noLoop).EnvelopeDecay |> should equal 0

[<Fact>]
let ``sweep は timer period をより高い pitch へ更新する`` () =
    // Pulse2, negate=true（高音=周期減）, shift=1, enabled, divider=0 → period -= period>>1
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 1
            SweepDivider = 0 }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal (0x200 - 0x100)

[<Fact>]
let ``pulse1 の negate は 1 を余分に減算する`` () =
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 1
            SweepDivider = 0 }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal (0x200 - 0x100 - 1)

// Pulse1 は 1 の補数（-c-1）、Pulse2 は 2 の補数（-c）。Pulse2 に Pulse1 の式が紛れないよう、同じ入力で比べる
[<Fact>]
let ``sweepTarget: negate は Pulse1=-c-1 / Pulse2=-c で差はちょうど 1`` () =
    let mk (isPulse1: bool) =
        { PulseChannel.initial isPulse1 with
            TimerPeriod = 0x200
            SweepNegate = true
            SweepShift = 1 }

    let p1 = PulseChannel.sweepTarget (mk true)
    let p2 = PulseChannel.sweepTarget (mk false)

    p1 |> should equal (0x200 - 0x100 - 1) // 1 の補数
    p2 |> should equal (0x200 - 0x100) // 2 の補数
    (p2 - p1) |> should equal 1

[<Fact>]
let ``4017 に bit7 付きで書き込むと即座に quarter と half frame をクロックする`` () =
    let apu =
        (Apu.initial ())
        |> fun a -> Apu.writeRegister a 0x4015us 0x01uy // Pulse1 enable
        |> fun a -> Apu.writeRegister a 0x4000us 0x00uy // duty0 / エンベロープモード / volume0 / halt なし
        |> fun a -> Apu.writeRegister a 0x4003us 0b0000_1000uy // 長さ index1=254、EnvelopeStart=true

    apu.Pulse1.LengthCounter |> should equal 254

    let after = Apu.writeRegister apu 0x4017us 0x80uy // 5 ステップ書き込み = 即 quarter+half
    after.Pulse1.EnvelopeDecay |> should equal 15 // quarter: エンベロープ start 適用
    after.Pulse1.LengthCounter |> should equal 253 // half: 長さ 254→253

[<Fact>]
let ``sweepMuted は period<8 で true`` () =
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 7 }

    PulseChannel.sweepMuted s |> should equal true

[<Fact>]
let ``sweepMuted は target>0x7FF で true`` () =
    // 大きい周期＋正方向シフトで target が $7FF を超える。
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 0x700
            SweepNegate = false
            SweepShift = 1 }

    PulseChannel.sweepMuted s |> should equal true

[<Fact>]
let ``sweepMuted は通常周期で false`` () =
    let s =
        { PulseChannel.initial true with
            TimerPeriod = 0x100
            SweepNegate = false
            SweepShift = 1 }

    PulseChannel.sweepMuted s |> should equal false

[<Fact>]
let ``clockSweep: divider>0 は分周器を1減らすだけで周期は変えない`` () =
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 1
            SweepPeriod = 5
            SweepDivider = 3
            SweepReload = false }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x200
    s'.SweepDivider |> should equal 2
    s'.SweepReload |> should equal false

[<Fact>]
let ``clockSweep: divider=0 で周期を更新し分周器を SweepPeriod へ再ロードする`` () =
    // 周期 0x200→0x100（Pulse2 negate・shift1）、divider は SweepPeriod=5 へ
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 1
            SweepPeriod = 5
            SweepDivider = 0
            SweepReload = false }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x100
    s'.SweepDivider |> should equal 5
    s'.SweepReload |> should equal false

[<Fact>]
let ``clockSweep: reload フラグは divider>0 でも分周器を再ロードし周期調整はスキップする`` () =
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 1
            SweepPeriod = 5
            SweepDivider = 3
            SweepReload = true }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x200
    s'.SweepDivider |> should equal 5
    s'.SweepReload |> should equal false

[<Fact>]
let ``clockSweep: SweepEnabled=false は周期を変えない（分周器の再ロードは起きる）`` () =
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = false
            SweepNegate = true
            SweepShift = 1
            SweepPeriod = 5
            SweepDivider = 0
            SweepReload = false }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x200 // 適用されない
    s'.SweepDivider |> should equal 5 // divider=0 なので再ロードは起きる

[<Fact>]
let ``clockSweep: SweepShift=0 は有効でも周期を変えない`` () =
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x200
            SweepEnabled = true
            SweepNegate = true
            SweepShift = 0
            SweepPeriod = 5
            SweepDivider = 0
            SweepReload = false }

    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x200

[<Fact>]
let ``clockSweep: ミュート中（target>0x7FF）は周期を更新しない`` () =
    // target=0x700+(0x700>>1)=0xA80 > 0x7FF
    let s =
        { PulseChannel.initial false with
            TimerPeriod = 0x700
            SweepEnabled = true
            SweepNegate = false
            SweepShift = 1
            SweepPeriod = 5
            SweepDivider = 0
            SweepReload = false }

    PulseChannel.sweepMuted s |> should equal true
    let s' = PulseChannel.clockSweep s
    s'.TimerPeriod |> should equal 0x700

[<Fact>]
let ``clockEnvelope: Volume>0 は分周器を Volume+1 クロックかけて減衰させる`` () =
    // start で decay=15・divider=3。divider が 3→2→1→0 と下がるあいだは 15 のまま
    let s0 =
        { PulseChannel.initial true with
            EnvelopeStart = true
            LengthHalt = false
            Volume = 3 }

    let s1 = PulseChannel.clockEnvelope s0 // start 適用
    s1.EnvelopeDecay |> should equal 15
    s1.EnvelopeDivider |> should equal 3

    let s4 =
        s1
        |> PulseChannel.clockEnvelope
        |> PulseChannel.clockEnvelope
        |> PulseChannel.clockEnvelope

    s4.EnvelopeDecay |> should equal 15 // divider が 0 になっただけ
    s4.EnvelopeDivider |> should equal 0

    let s5 = PulseChannel.clockEnvelope s4
    s5.EnvelopeDecay |> should equal 14 // divider=0 のクロックで初めて 1 段減衰
    s5.EnvelopeDivider |> should equal 3 // Volume へ再ロード

[<Fact>]
let ``output: ConstantVolume=false のときは EnvelopeDecay を音量に使う`` () =
    let s =
        { PulseChannel.initial true with
            Enabled = true
            Duty = 0
            DutyStep = 1 // duty0 の出力ありステップ
            ConstantVolume = false
            Volume = 3
            EnvelopeDecay = 9
            LengthCounter = 1
            TimerPeriod = 8 }

    PulseChannel.output s |> should equal 9
