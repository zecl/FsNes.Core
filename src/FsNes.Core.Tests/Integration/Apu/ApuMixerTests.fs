module FsNes.Core.Tests.Integration.Apu.ApuMixerTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// 出典: blargg apu_mixer（christopherpow/nes-test-roms）。DMC で逆の波を足して打ち消し、残る音を耳で聞く ROM。
// $6000 は最後まで走ると 0 になるだけなので、2 つのビープの間に残る音の大きさも測る。

let private runMixer (rom: string) =
    let result = BlarggApuRunner.runMixer rom 30_000_000

    Assert.True(
        result.ExitCode = 0,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )

[<RomFact("apu_mixer/square.nes"); Trait("Category", "Rom")>]
let ``apu_mixer square が最後まで走る`` () = runMixer "square.nes"

[<RomFact("apu_mixer/triangle.nes"); Trait("Category", "Rom")>]
let ``apu_mixer triangle が最後まで走る`` () = runMixer "triangle.nes"

[<RomFact("apu_mixer/noise.nes"); Trait("Category", "Rom")>]
let ``apu_mixer noise が最後まで走る`` () = runMixer "noise.nes"

[<RomFact("apu_mixer/dmc.nes"); Trait("Category", "Rom")>]
let ``apu_mixer dmc が最後まで走る`` () = runMixer "dmc.nes"

let private record (rom: string) : float[] =
    match NesEmulator.LoadRom(TestRomPaths.rom $"apu_mixer/{rom}") with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        [| for _ in 1..1200 do
               emu.RunFrame()
               yield! emu.DrainAudio() |> Array.map float |]

/// 5 秒目から 1 秒ごとの、打ち消しの残り（ビープを 0 dB とする）
let private leftBySecond (rom: string) (seconds: int) : float list =
    let x = record rom
    let beep = AudioLevel.level x 224

    [ for s in 5 .. 4 + seconds ->
          let power =
              [ 4; 16; 28; 40; 52 ]
              |> List.averageBy (fun k -> 10.0 ** (AudioLevel.level x (60 * s + k) / 10.0))

          10.0 * log10 power - beep ]

// 答えは、5 つのチャンネルの音量を 1 CPU サイクルごとに nesdev の式へ通した波の残り。平均も標本化もしない。
// DMC の刻みは 128 段なので、正しく混ぜても無音にはならない。
let private nearFormula (rom: string) (formula: float list) =
    let left = leftBySecond rom formula.Length

    for s, (got, want) in List.indexed (List.zip left formula) do
        Assert.True(abs (got - want) < 1.0, $"{rom} {s + 5} 秒: {got:F1} dB、式では {want:F1} dB")

[<RomFact("apu_mixer/square.nes"); Trait("Category", "Rom")>]
let ``square の打ち消しの残りは、式から計算した残りと 1 dB も違わない`` () =
    nearFormula "square.nes" [ -41.3; -43.8; -40.3; -38.9; -40.5; -40.5; -37.6; -37.1; -35.0; -33.7 ]

[<RomFact("apu_mixer/triangle.nes"); Trait("Category", "Rom")>]
let ``triangle の打ち消しの残りは、式から計算した残りと 1 dB も違わない`` () =
    nearFormula "triangle.nes" [ -37.4; -36.5; -35.4; -34.4 ]

[<RomFact("apu_mixer/dmc.nes"); Trait("Category", "Rom")>]
let ``dmc の打ち消しの残りは、式から計算した残りと 1 dB も違わない`` () =
    nearFormula "dmc.nes" [ -39.7; -39.6; -38.9; -37.9; -37.6; -37.3 ]

// 雑音そのものは残り、その中の 1 kHz の音だけを打ち消す ROM。合否は耳で決めるので、-30 dB を超える退行だけを見る。
// いまの値は -31.3 dB で、noise の重みを 2% 上げると -29.1 dB になる。
[<RomFact("apu_mixer/noise.nes"); Trait("Category", "Rom")>]
let ``noise に残る 1 kHz の音は、ビープより 30 dB 以上小さい`` () =
    let x = record "noise.nes"
    let at (seconds: float) = int (seconds * 44100.0)
    let beep = AudioLevel.tone1k x (at 3.72)

    let left =
        List.averageBy (fun i -> AudioLevel.tone1k x (at 4.5 + i * 8192)) [ 0..64 ]

    let db = 10.0 * log10 (max left 1.0 / beep)
    Assert.InRange(db, -200.0, -30.0)

let private sha (xs: int16[]) =
    System.Security.Cryptography.SHA256.HashData(
        System.Runtime.InteropServices.MemoryMarshal.AsBytes(System.ReadOnlySpan xs)
    )
    |> System.Convert.ToHexStringLower

/// 1200 コマぶんの (全体の音, 5 チャンネルの音を 1 標本ずつ交互に並べたもの)
let private pcm (rom: string) (stems: bool) : int16[] * int16[] =
    match NesEmulator.LoadRom(TestRomPaths.rom $"apu_mixer/{rom}") with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator
        let split = loaded :> IAudioStems
        split.StemsEnabled <- stems
        let mix = ResizeArray<int16>()
        let each = ResizeArray<int16>()

        for _ in 1..1200 do
            emu.RunFrame()

            if stems then
                let m, s = split.DrainAudioStems()
                mix.AddRange m
                each.AddRange s
            else
                mix.AddRange(emu.DrainAudio())

        mix.ToArray(), each.ToArray()

// 変えるときは音を聞き直してから入れ替える。並びは 全体・パルス 1・パルス 2・三角・ノイズ・DMC
let private sameSound (rom: string) (want: string list) =
    let mix, _ = pcm rom false
    let mixWithStems, stems = pcm rom true
    Assert.True((mix = mixWithStems), $"{rom}: チャンネル別を取ると全体の音が変わる")

    let channel i =
        Array.init (stems.Length / 5) (fun k -> stems.[k * 5 + i])

    let got = sha mix :: List.init 5 (channel >> sha)
    Assert.True((got = want), $"""{rom}: {String.concat " " got}""")

[<RomFact("apu_mixer/square.nes"); Trait("Category", "Rom")>]
let ``apu_mixer square の音が正解のハッシュと一致する`` () =
    [ "0053ea98a081e14bbf30d4541d9dbcc5a7c9b8f288713dbe4c30b6cae261294f"
      "9da5d40c031e75ae6ed823bff9142bb393e6be2877f54f723f40250ccde42077"
      "316f4b7dede0a409590498c49e0f0c5a1e1aa30b8618b69244906392d011bd1a"
      "8b7cc68853c6d5681e6bf20e6e87957c22e32476ff8fdbcbac153df6624596d3"
      "f3e60b408848a83756ac510d62d4a5e540b074ed579ef243b8be9a8ef0415fac"
      "c8717a821d44fd7a7589572e5137a6b69ff87e778748869f3cd32597c4477208" ]
    |> sameSound "square.nes"

[<RomFact("apu_mixer/triangle.nes"); Trait("Category", "Rom")>]
let ``apu_mixer triangle の音が正解のハッシュと一致する`` () =
    [ "ba312947b3d1858b70b497854dc7284b74fdde8a1004d4cd96973d432ea9255d"
      "3055cc4546d1dc3ea524014922f061980f0967a9b689716dd9dc4c9dc56437a2"
      "42a71d0b857b936390c42dc78b925a357d1bba9bc43a300e8ba1f7a40ef8414d"
      "fe9769df1a56a5ee2720b88cf6dcbeec594985783a5fdb40b2be8ccfdc98e6b8"
      "42a71d0b857b936390c42dc78b925a357d1bba9bc43a300e8ba1f7a40ef8414d"
      "ecfd8aa8dc412c7f03a7cbb71053d9abe0b71578f2438c4839c66749e24c10df" ]
    |> sameSound "triangle.nes"

[<RomFact("apu_mixer/noise.nes"); Trait("Category", "Rom")>]
let ``apu_mixer noise の音が正解のハッシュと一致する`` () =
    [ "3aec6972757177193e4cc80bb5633274ee2907a5eee7c2ee54697a9d8673df69"
      "88c3edf1c6b1466343e96c799e1dc80c37e014dbe91778dca168e635e2ef4efa"
      "01373a0a9dee7c839aa7da9dc19cabf820dc49c61ae00c17d75ac96a87eb44c4"
      "4eff078c69101dbceb9d96a15385a303f038c7f75d06b20ca3ae23bd9099bd3e"
      "aeabf4ee500c607b9b626c7f83274d7559482a0932e5fae1c8de46eb695f430b"
      "28505758ce442620eefc41751b99ceb5e5e32beb5e1e9ceb5c8591332daae6d4" ]
    |> sameSound "noise.nes"

[<RomFact("apu_mixer/dmc.nes"); Trait("Category", "Rom")>]
let ``apu_mixer dmc の音が正解のハッシュと一致する`` () =
    [ "70afb5a6f6f2f8521629112550a1f13e8df0971ecf40f20da9ab957eaa60bb48"
      "030e72ad0c036e6d26627d795ed267e42dcf4f85086d303a17d9fe4741166bd7"
      "42a71d0b857b936390c42dc78b925a357d1bba9bc43a300e8ba1f7a40ef8414d"
      "9866710ab1311a120a0e82b8ea4378216699964a084e03ae9a66f9b74fc26a7d"
      "42a71d0b857b936390c42dc78b925a357d1bba9bc43a300e8ba1f7a40ef8414d"
      "317ece41b4439c0004d9553c556f272a23c62983e1c410a92faa5353f176f867" ]
    |> sameSound "dmc.nes"
