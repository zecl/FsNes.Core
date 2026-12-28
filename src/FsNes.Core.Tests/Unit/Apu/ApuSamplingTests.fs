module FsNes.Core.Tests.Unit.Apu.ApuSamplingTests

open Xunit
open FsNes.Core.Apu

// 1 フレーム ≒ 29780 CPU サイクル（NTSC: 1789773 / 60.0988）。
let private cyclesPerFrame = 29780

let private tickN (n: int) (state: ApuState) : ApuState =
    let mutable s = state

    for _ in 1..n do
        s <- Apu.tickCpuCycle s 0

    s

[<Fact>]
let ``1 フレーム分の tick は約 734 samples を生む`` () =
    let s = tickN cyclesPerFrame (Apu.initial ())
    // 29780 * 44100 / 1789773 ≒ 733.7
    Assert.InRange(s.PcmCount, 730, 740)

[<Fact>]
let ``Apu.initial は呼び出しごとに独立した PcmBuffer を返す（インスタンス間で共有しない）`` () =
    let a = (Apu.initial ())
    let b = (Apu.initial ())
    a.PcmBuffer.[0] <- 12345s
    Assert.Equal(0s, b.PcmBuffer.[0])

[<Fact>]
let ``drainPcm はバッファ済み samples を返し buffer を空にする`` () =
    let s = tickN cyclesPerFrame (Apu.initial ())
    let n = s.PcmCount
    let s', samples = Apu.drainPcm s
    Assert.Equal(n, samples.Length)
    Assert.Equal(0, s'.PcmCount)

[<Fact>]
let ``sample rate は複数フレームにわたり安定している`` () =
    // リングバッファの容量 8192 を超えないよう、途中で取り出しながら数える
    let mutable s = (Apu.initial ())
    let mutable total = 0

    for _ in 1..10 do
        s <- tickN cyclesPerFrame s
        let s', samples = Apu.drainPcm s
        total <- total + samples.Length
        s <- s'
    // 10 フレーム = 297800 サイクル → 297800 * 44100 / 1789773 ≒ 7337
    Assert.InRange(total, 7320, 7350)

[<Fact>]
let ``expansionLevel=0 は非拡張マッパーの出力を変えない（silence は 0 のまま）`` () =
    let s = tickN cyclesPerFrame (Apu.initial ())
    let _, samples = Apu.drainPcm s
    Assert.True(samples |> Array.forall (fun x -> x = 0s))

[<Fact>]
let ``expansionLevel が正なら silence でも出力を線形加算で持ち上げる`` () =
    // 61 は 6 bit DAC の最大
    let mutable s = Apu.initial ()

    for _ in 1..300 do
        s <- Apu.tickCpuCycle s 61

    let _, samples = Apu.drainPcm s
    Assert.True(samples |> Array.exists (fun x -> x > 0s))

[<Fact>]
let ``expansionLevel が負なら silence でも負サンプルへ振れる（N163 bipolar・下限0で切らない）`` () =
    // N163 は -8 のずれがあり負にも振れる。下限を 0 にすると、負の側が切れて音が割れる
    let mutable s = Apu.initial ()

    for _ in 1..300 do
        s <- Apu.tickCpuCycle s -61

    let _, samples = Apu.drainPcm s
    Assert.True(samples |> Array.exists (fun x -> x < 0s))
