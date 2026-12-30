module FsNes.Core.Tests.Unit.Apu.AudioBufferTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

[<Fact>]
let ``push してから drain は samples を順序どおり返す`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    let w1, c1 = AudioBuffer.push buf 0 0 10s
    let w2, c2 = AudioBuffer.push buf w1 c1 20s
    let w3, c3 = AudioBuffer.push buf w2 c2 30s
    c3 |> should equal 3
    AudioBuffer.drain buf w3 c3 |> should equal [| 10s; 20s; 30s |]

[<Fact>]
let ``count はオーバーフロー時に capacity を超えない`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    let mutable w = 0
    let mutable c = 0
    // 容量より 5 個多く積む（古い 5 個は消える）
    for i in 0 .. AudioBuffer.Capacity + 4 do
        let w', c' = AudioBuffer.push buf w c (int16 i)
        w <- w'
        c <- c'

    c |> should equal AudioBuffer.Capacity

[<Fact>]
let ``overflow は最新の samples を保持する`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    let mutable w = 0
    let mutable c = 0

    for i in 0 .. AudioBuffer.Capacity + 4 do
        let w', c' = AudioBuffer.push buf w c (int16 i)
        w <- w'
        c <- c'

    let drained = AudioBuffer.drain buf w c
    drained.Length |> should equal AudioBuffer.Capacity
    // 最新は Capacity+4、最古は 5（0..4 は消えた）
    drained.[drained.Length - 1] |> should equal (int16 (AudioBuffer.Capacity + 4))
    drained.[0] |> should equal 5s

[<Theory>]
[<InlineData(3, 5)>]
[<InlineData(5, 5)>]
[<InlineData(0, 4)>]
[<InlineData(0, 8192)>]
[<InlineData(7, 8192)>]
[<InlineData(100, 0)>]
let ``drain は端をまたいでも、書いた順に全部返す`` (write: int, count: int) =
    let buf = Array.init AudioBuffer.Capacity (fun i -> int16 (i + 1))

    let expected =
        Array.init count (fun i -> int16 ((write - count + i + AudioBuffer.Capacity) % AudioBuffer.Capacity + 1))

    Assert.Equal<int16[]>(expected, AudioBuffer.drain buf write count)

[<Fact>]
let ``tail は write 後方の直近 N を時系列順で返す（wrap 無し）`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    // index 6,7,8,9 に 60,70,80,90 を置く。write=10。
    buf.[6] <- 60s
    buf.[7] <- 70s
    buf.[8] <- 80s
    buf.[9] <- 90s
    AudioBuffer.tail buf 10 4 |> should equal [| 60s; 70s; 80s; 90s |]

[<Fact>]
let ``tail は wrap を跨いで巡回読みする（write=2,N=4）`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    // 直近4は index 8190,8191,0,1。
    buf.[8190] <- 1s
    buf.[8191] <- 2s
    buf.[0] <- 3s
    buf.[1] <- 4s
    AudioBuffer.tail buf 2 4 |> should equal [| 1s; 2s; 3s; 4s |]

[<Fact>]
let ``tail は write=0 近傍で末尾から読む（直近=配列末尾）`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    buf.[AudioBuffer.Capacity - 2] <- 11s
    buf.[AudioBuffer.Capacity - 1] <- 22s
    AudioBuffer.tail buf 0 2 |> should equal [| 11s; 22s |]

[<Fact>]
let ``tail は N=0 で空・N>Capacity で Capacity にクランプ`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    (AudioBuffer.tail buf 100 0).Length |> should equal 0

    (AudioBuffer.tail buf 100 (AudioBuffer.Capacity + 500)).Length
    |> should equal AudioBuffer.Capacity

[<Fact>]
let ``tail は非破壊（buffer/write を変えず・PcmCount に依存しない）`` () =
    let buf = Array.zeroCreate<int16> AudioBuffer.Capacity
    buf.[5] <- 99s
    let snapshot = Array.copy buf
    // 未読が無くても、直近の値は読める
    let t = AudioBuffer.tail buf 6 1
    t |> should equal [| 99s |]
    buf |> should equal snapshot

// Apu.initial が配列を module レベルの値から取ると、全インスタンスが 1 本の PcmBuffer を踏み合う。
// ApuState に可変配列を足したら、ここに 1 行足す。中身はどちらも 0 埋めで等しいので、参照の同一性を見る
[<Fact>]
let ``Apu.initial の可変配列はインスタンスごとに独立している`` () =
    let a = Apu.initial ()
    let b = Apu.initial ()
    System.Object.ReferenceEquals(a.PcmBuffer, b.PcmBuffer) |> should equal false
