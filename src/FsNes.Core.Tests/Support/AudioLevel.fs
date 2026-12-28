module FsNes.Core.Tests.Support.AudioLevel

/// 44.1 kHz の 1 コマ分のサンプル数
[<Literal>]
let Frame = 735

[<Literal>]
let private Window = 2048

// 200〜8000 Hz の大きさ（dB）
let level (x: float[]) (frame: int) : float =
    let part = Array.sub x ((frame + 1) * Frame) Window
    let mean = Array.average part

    let windowed =
        part
        |> Array.mapi (fun i v ->
            (v - mean)
            * (0.5 - 0.5 * cos (2.0 * System.Math.PI * float i / float (Window - 1))))

    let mutable power = 0.0

    for bin in 10..371 do
        let w = 2.0 * System.Math.PI * float bin / float Window
        let mutable re = 0.0
        let mutable im = 0.0

        for i in 0 .. Window - 1 do
            re <- re + windowed.[i] * cos (w * float i)
            im <- im + windowed.[i] * sin (w * float i)

        power <- power + re * re + im * im

    10.0 * log10 power

[<Literal>]
let private ToneWindow = 8192

/// 1 kHz の音の強さ（まわりの雑音を引いたもの）。at は最初のサンプルの番号
let tone1k (x: float[]) (at: int) : float =
    let part = Array.sub x at ToneWindow
    let mean = Array.average part

    let windowed =
        part
        |> Array.mapi (fun i v ->
            (v - mean)
            * (0.5 - 0.5 * cos (2.0 * System.Math.PI * float i / float (ToneWindow - 1))))

    let power bin =
        let c = 2.0 * cos (2.0 * System.Math.PI * float bin / float ToneWindow)
        let mutable s1 = 0.0
        let mutable s2 = 0.0

        for v in windowed do
            let s = v + c * s1 - s2
            s2 <- s1
            s1 <- s

        s1 * s1 + s2 * s2 - c * s1 * s2

    // 1 kHz はビン 186。前後 40 ビンから中心の近くを除いた平均を、雑音の強さとする
    let noise =
        [ 146..226 ]
        |> List.filter (fun bin -> abs (bin - 186) > 8)
        |> List.averageBy power

    List.sumBy power [ 183..189 ] - 7.0 * noise
