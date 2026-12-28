module FsNes.Core.Tests.Unit.Emulator.NesEmulatorTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.NestestRunner

[<RomFact("nestest.nes")>]
let ``RunFrame は PPU の frame count を 1 進める`` () =
    let path = NestestRunner.nestestRomPath ()

    match NesEmulator.LoadRom path with
    | Error e -> failwithf "ROM 読み込み失敗: %A" e
    | Ok emu ->
        let before = (NesMachine.ppu emu.Machine).FrameCount
        (emu :> IEmulator).RunFrame()
        let after = (NesMachine.ppu emu.Machine).FrameCount

        after |> should equal (before + 1UL)

[<RomFact("nestest.nes")>]
let ``FrameBuffer は 256x240 の ARGB pixel を公開する`` () =
    let path = NestestRunner.nestestRomPath ()

    match NesEmulator.LoadRom path with
    | Error e -> failwithf "ROM 読み込み失敗: %A" e
    | Ok emu ->
        let fb = (emu :> IEmulator).FrameBuffer
        fb.Length |> should equal (256 * 240)

[<RomFact("nestest.nes")>]
let ``AudioSampleRate は 44100`` () =
    let path = NestestRunner.nestestRomPath ()

    match NesEmulator.LoadRom path with
    | Error e -> failwithf "ROM 読み込み失敗: %A" e
    | Ok emu -> (emu :> IEmulator).AudioSampleRate |> should equal 44100

[<RomFact("nestest.nes")>]
let ``RunFrame は audio samples を生成し DrainAudio がそれを返してから空にする`` () =
    let path = NestestRunner.nestestRomPath ()

    match NesEmulator.LoadRom path with
    | Error e -> failwithf "ROM 読み込み失敗: %A" e
    | Ok emu ->
        let e = emu :> IEmulator
        e.RunFrame()
        // 1 フレームで約 734 サンプル。無音でも作る
        let samples = e.DrainAudio()
        Assert.InRange(samples.Length, 700, 760)
        (e.DrainAudio()).Length |> should equal 0
