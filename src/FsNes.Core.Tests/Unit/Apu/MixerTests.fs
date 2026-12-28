module FsNes.Core.Tests.Unit.Apu.MixerTests

open Xunit
open FsNes.Core.Apu

// 期待値は NESdev の式から計算した値。出典: https://www.nesdev.org/wiki/APU_Mixer

let private eps = 1e-6

[<Fact>]
let ``全て 0 の mix は無音`` () =
    Assert.Equal(0.0, Mixer.mix 0 0 0 0 0, eps)

[<Fact>]
let ``pulse 15 単独`` () =
    Assert.Equal(0.1493768176, Mixer.mix 15 0 0 0 0, eps)

[<Fact>]
let ``pulse は分割ではなく合計が効く`` () =
    Assert.Equal(Mixer.mix 15 0 0 0 0, Mixer.mix 8 7 0 0 0, eps)

[<Fact>]
let ``triangle 15 単独`` () =
    Assert.Equal(0.2464120489, Mixer.mix 0 0 15 0 0, eps)

[<Fact>]
let ``noise 15 単独`` () =
    Assert.Equal(0.1744305364, Mixer.mix 0 0 0 15 0, eps)

[<Fact>]
let ``dmc 64 単独は 0..127 の範囲を使う`` () =
    Assert.Equal(0.3521785247, Mixer.mix 0 0 0 0 64, eps)

[<Fact>]
let ``全 channel 最大でも 1 未満に収まる`` () =
    let m = Mixer.mix 15 15 15 15 127
    Assert.Equal(0.9999993508, m, eps)
    Assert.True(m < 1.0, $"mix should stay below 1.0 but was {m}")

[<Fact>]
let ``pulseOut と tndOut は空グループで 0`` () =
    Assert.Equal(0.0, Mixer.pulseOut 0 0, eps)
    Assert.Equal(0.0, Mixer.tndOut 0 0 0, eps)

[<Theory>]
[<InlineData(40)>]
[<InlineData(41)>]
let ``値が変わらない区間の平均は瞬間の値と同じ`` (cycles: int) =
    Assert.Equal(Mixer.pulseOut 8 4, Mixer.average (Mixer.pulseLevel 12 * cycles) cycles, eps)
    Assert.Equal(Mixer.tndOut 10 6 50, Mixer.average (Mixer.tndLevel 10 6 50 * cycles) cycles, eps)

[<Fact>]
let ``表は、音量の組み合わせの全部で式と同じ値になる`` () =
    for p in 0..30 do
        Assert.Equal(Mixer.pulseOut p 0, Mixer.average (Mixer.pulseLevel p) 1, eps)

    for t in 0..15 do
        for n in 0..15 do
            for d in 0..127 do
                Assert.Equal(Mixer.tndOut t n d, Mixer.average (Mixer.tndLevel t n d) 1, eps)

[<Fact>]
let ``いちばん大きい音を 41 サイクル足しても、途中の合計はあふれない`` () =
    Assert.InRange(Mixer.pulseLevel 30 + Mixer.tndLevel 15 15 127, 1, System.Int32.MaxValue / 41)
