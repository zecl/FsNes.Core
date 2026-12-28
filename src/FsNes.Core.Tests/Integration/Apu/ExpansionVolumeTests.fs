module FsNes.Core.Tests.Integration.Apu.ExpansionVolumeTests

open System.IO
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// nes-audio-tests の db_*。APU の矩形波と拡張音源の矩形波を 120 コマずつ、約 440 Hz で鳴らす。合否は出さない。
// 答えは NSFe の既定の音量（https://www.nesdev.org/wiki/NSFe の mixe）と、N163 は submapper の範囲の真ん中。
// 大きさの比べ方は、実機を測った人たちと同じ RMS の差（https://forums.nesdev.org/viewtopic.php?t=17741 ）。

/// 音の真ん中の 100 コマ。鳴り始めは VRC7 のキーオンがあるので外す
let private apu = 368, 100

let private expansion = 548, 100

[<Literal>]
let private Tolerance = 0.2

let private bytes (name: string) =
    File.ReadAllBytes(TestRomPaths.rom $"nes_audio_tests/{name}.nes")

let private withSubmapper (n: int) (rom: byte[]) =
    let copy = Array.copy rom
    copy.[8] <- byte (n <<< 4) ||| (copy.[8] &&& 0x0Fuy)
    copy

let private rms (frames: float[][]) (start: int, count: int) : float =
    let x = Array.sub frames start count |> Array.concat
    let mean = Array.average x
    sqrt (x |> Array.averageBy (fun v -> (v - mean) * (v - mean)))

let private play (rom: byte[]) : float * float =
    match NesEmulator.LoadRomBytes rom with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        let frames =
            [| for _ in 1..660 do
                   emu.RunFrame()
                   emu.DrainAudio() |> Array.map float |]

        rms frames apu, rms frames expansion

let private shouldBe (name: string) (expected: float) (rom: byte[]) =
    let a, e = play rom
    Assert.True(a > 1000.0, $"{name}: APU の矩形波が鳴っていない（RMS {a:F1}）")
    let db = 20.0 * log10 (e / a)
    Assert.True(abs (db - expected) <= Tolerance, $"{name}: {db:F2} dB（答え {expected:F2} dB）")

[<RomFact("nes_audio_tests/db_vrc6a.nes"); Trait("Category", "Rom")>]
let ``拡張音源の矩形波の大きさは、APU の矩形波と比べた実機の値に合う`` () =
    bytes "db_vrc6a" |> shouldBe "VRC6（mapper 24）" 0.0
    bytes "db_vrc6b" |> shouldBe "VRC6（mapper 26）" 0.0
    bytes "db_vrc7" |> shouldBe "VRC7" 11.0
    bytes "db_5b" |> shouldBe "5B" -1.3
    bytes "db_mmc5" |> shouldBe "MMC5" 0.0

[<RomFact("nes_audio_tests/db_n163.nes"); Trait("Category", "Rom")>]
let ``N163 の大きさは submapper で決まり、分からないときは 5 と同じ`` () =
    let rom = bytes "db_n163"
    rom |> withSubmapper 3 |> shouldBe "submapper 3" 12.0
    rom |> withSubmapper 4 |> shouldBe "submapper 4" 16.5
    rom |> withSubmapper 5 |> shouldBe "submapper 5" 18.75
    rom |> withSubmapper 0 |> shouldBe "submapper 0" 18.75

    let _, silent = rom |> withSubmapper 2 |> play
    Assert.Equal(0.0, silent)
