module FsNes.Core.Tests.Integration.Apu.VolumeTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.AudioLevel

// volume_tests/volumes。合否を出さず、音の大きさの釣り合いで判定する。
// A を押すと 12 個の音を 3 回鳴らす。3 回の違いは $4011 の値（0・48・96）。
// 期待値は ROM に付いている実機の録音（recordings/nes-001.ogg）を下の level と同じ式で測り、3 番目の音を 0 dB にした値。

[<Literal>]
let private Rom = "volume_tests/volumes.nes"

let private names =
    [ "矩形1 1/8"
      "矩形1 1/4"
      "矩形1 1/2"
      "矩形1 3/4"
      "矩形1+2 1/8"
      "矩形1+2 1/4"
      "矩形1+2 1/2"
      "矩形1+2 3/4"
      "三角"
      "ノイズ 長"
      "ノイズ 短"
      "DAC" ]

let private recorded =
    [ -3.53
      -1.15
      0.0
      -1.27
      1.20
      3.57
      4.73
      3.45
      -0.25
      -8.34
      -10.88
      0.01
      -3.73
      -1.35
      -0.18
      -1.41
      1.06
      3.42
      4.61
      3.32
      -3.79
      -12.00
      -10.06
      -2.65
      -3.81
      -1.48
      -0.25
      -1.47
      0.96
      3.37
      4.53
      3.25
      -6.37
      -15.67
      -16.19
      -6.30 ]

// 短いノイズは、シフトレジスタが 93 段の 352 通りのどの並びに入るかで大きさが変わる。
// 352 通りを同じ式で測った最小と最大に、0.5 dB の余裕を足した範囲。録音の 3 つもこの中に入る。
let private shortNoise = [ -12.1, -2.2; -15.3, -5.4; -18.0, -8.1 ]

let private play () : float[] =
    match NesEmulator.LoadRom(TestRomPaths.rom Rom) with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        [| for i in 0..3599 do
               emu.SetInput(0, (if i >= 60 && i < 66 then 1uy else 0uy))
               emu.RunFrame()
               yield! emu.DrainAudio() |> Array.map float |]

let private starts (x: float[]) : int list =
    let swing =
        [| for i in 0 .. x.Length / Frame - 1 do
               let part = Array.sub x (i * Frame) Frame
               yield Array.max part - Array.min part |]

    let limit = Array.max swing * 0.05

    let rec go i acc =
        if i >= swing.Length then
            List.rev acc
        elif swing.[i] <= limit then
            go (i + 1) acc
        else
            let mutable j = i

            while j < swing.Length && swing.[j] > limit do
                j <- j + 1

            go j (if j - i >= 30 then i :: acc else acc)

    go 0 []

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``volumes の音の大きさの釣り合いは、実機の録音と 2 dB 以内で合う`` () =
    let x = play ()
    let at = starts x
    Assert.Equal(recorded.Length, at.Length)
    let levels = at |> List.map (level x)
    let zero = levels.[2]

    let far =
        [ for i in 0 .. recorded.Length - 1 do
              let actual = levels.[i] - zero

              let low, high =
                  if i % 12 = 10 then
                      shortNoise.[i / 12]
                  else
                      recorded.[i] - 2.0, recorded.[i] + 2.0

              if actual < low || actual > high then
                  yield sprintf "$4011=%d %s %+.2f dB（録音 %+.2f dB）" (i / 12 * 48) names.[i % 12] actual recorded.[i] ]

    Assert.Equal<string list>([], far)
