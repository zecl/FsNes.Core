module FsNes.Core.Tests.Unit.Apu.AudibleMaskTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

[<Fact>]
let ``maskedMix allOn は素の Mixer.mix と一致（ミュートなし=出荷時 bit 一致）`` () =
    let raw = Mixer.mix 8 4 10 6 50

    AudibleMask.maskedMix AudibleMask.allOn 8 4 10 6 50
    |> should (equalWithin 1e-9) raw

[<Fact>]
let ``maskedMix は muted ch の output だけを 0 にして mix（他 ch は素通り）`` () =
    let maskP1 =
        { AudibleMask.allOn with
            Pulse1 = false }

    AudibleMask.maskedMix maskP1 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 0 4 10 6 50)

    let maskD = { AudibleMask.allOn with Dmc = false }

    AudibleMask.maskedMix maskD 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 8 4 10 6 0)

[<Fact>]
let ``solo i は ch i のみ可聴・他 4ch は 0`` () =
    AudibleMask.maskedMix (AudibleMask.solo 0) 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 8 0 0 0 0) // Pulse1

    AudibleMask.maskedMix (AudibleMask.solo 2) 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 0 0 10 0 0) // Triangle

    AudibleMask.maskedMix (AudibleMask.solo 4) 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 0 0 0 0 50) // DMC

[<Fact>]
let ``solo 範囲外は allOn（安全側）`` () =
    AudibleMask.solo 5 |> should equal AudibleMask.allOn
    AudibleMask.solo -1 |> should equal AudibleMask.allOn

[<Fact>]
let ``maskedMix の全 mute は無音（Mixer.mix 0 と一致）`` () =
    let allOff =
        { Pulse1 = false
          Pulse2 = false
          Triangle = false
          Noise = false
          Dmc = false }

    AudibleMask.maskedMix allOff 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 0 0 0 0 0)

[<Fact>]
let ``allOn は全 ch true`` () =
    AudibleMask.allOn.Pulse1 |> should equal true
    AudibleMask.allOn.Pulse2 |> should equal true
    AudibleMask.allOn.Triangle |> should equal true
    AudibleMask.allOn.Noise |> should equal true
    AudibleMask.allOn.Dmc |> should equal true

[<Fact>]
let ``非allOn な mask は tick を進めても変わらない`` () =
    let masked =
        { (Apu.initial ()) with
            AudibleMask = AudibleMask.solo 2 }

    let after = Apu.tickCycles masked 30000
    after.AudibleMask |> should equal (AudibleMask.solo 2)

[<Fact>]
let ``toggle は指定 ch の可聴を反転（単発）`` () =
    let m = AudibleMask.toggle 0 AudibleMask.allOn
    m.Pulse1 |> should equal false
    m.Pulse2 |> should equal true
    m.Triangle |> should equal true
    m.Noise |> should equal true
    m.Dmc |> should equal true

[<Fact>]
let ``toggle を同 ch に 2 回で元に戻る`` () =
    AudibleMask.toggle 0 (AudibleMask.toggle 0 AudibleMask.allOn)
    |> should equal AudibleMask.allOn

[<Fact>]
let ``toggle は ch 独立に積み上がる（2ch・3ch ミュートが可能）`` () =
    let two = AudibleMask.toggle 1 (AudibleMask.toggle 0 AudibleMask.allOn)
    two.Pulse1 |> should equal false
    two.Pulse2 |> should equal false
    two.Triangle |> should equal true
    two.Noise |> should equal true
    two.Dmc |> should equal true

    let three = AudibleMask.toggle 2 two
    three.Pulse1 |> should equal false
    three.Pulse2 |> should equal false
    three.Triangle |> should equal false
    three.Noise |> should equal true
    three.Dmc |> should equal true

[<Fact>]
let ``toggle 範囲外は無変化`` () =
    AudibleMask.toggle 5 AudibleMask.allOn |> should equal AudibleMask.allOn
    AudibleMask.toggle -1 AudibleMask.allOn |> should equal AudibleMask.allOn

[<Fact>]
let ``isAudible は toggle と同じ ch 番号でフィールドを引く`` () =
    // toggle と番号がずれると、画面の表示と違う ch が消える
    for ch in 0..4 do
        let toggled = AudibleMask.toggle ch AudibleMask.allOn

        for other in 0..4 do
            AudibleMask.isAudible other toggled |> should equal (other <> ch)

[<Fact>]
let ``isAudible 範囲外は true（安全側＝toggle の無変化と対）`` () =
    AudibleMask.isAudible -1 AudibleMask.allOn |> should equal true
    AudibleMask.isAudible 5 AudibleMask.allOn |> should equal true

[<Fact>]
let ``allAudible は 1 ch でも mute されていれば false`` () =
    AudibleMask.allAudible AudibleMask.allOn |> should equal true

    for ch in 0..4 do
        AudibleMask.toggle ch AudibleMask.allOn
        |> AudibleMask.allAudible
        |> should equal false

[<Fact>]
let ``toggleAll は全 on のときだけ全 mute、それ以外は全 on 復元`` () =
    let allMuted = AudibleMask.toggleAll AudibleMask.allOn
    AudibleMask.allAudible allMuted |> should equal false

    for ch in 0..4 do
        AudibleMask.isAudible ch allMuted |> should equal false

    for ch in 0..4 do
        AudibleMask.toggle ch AudibleMask.allOn
        |> AudibleMask.toggleAll
        |> should equal AudibleMask.allOn

    AudibleMask.toggleAll allMuted |> should equal AudibleMask.allOn
