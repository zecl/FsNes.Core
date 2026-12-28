module FsNes.Core.Tests.Integration.Emulator.ApuCatchUpTests

open System.IO
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

let private apuSuites =
    set [ "apu_test"; "apu_reset"; "apu_mixer"; "dmc_dma"; "sprdma_and_dmc_dma" ]

let private framesFor (path: string) : int =
    let suite = Path.GetFileName(Path.GetDirectoryName path |> string)

    if suite = "nes_audio_tests" then 600
    elif apuSuites.Contains suite then 60
    else 10

let private load (path: string) (deferred: bool) : NesEmulator =
    match NesEmulator.LoadRom path with
    | Ok emu ->
        NesMachine.setApuCatchUp deferred emu.Machine
        emu
    | Error e -> failwith $"{path}: {e}"

let private frameState (withSave: bool) (emu: NesEmulator) : string * int16[] * byte[] =
    let e = emu :> IEmulator
    let s = emu :> ISaveState
    let cpu = NesMachine.cpu emu.Machine

    let regs =
        $"A={cpu.A} X={cpu.X} Y={cpu.Y} P={cpu.P} SP={cpu.SP} PC={cpu.PC} cyc={cpu.Cycles}"

    let pcm = e.DrainAudio()
    regs, pcm, (if withSave then s.SaveState() else [||])

let private compare (path: string) : string option =
    let slow = load path false
    let fast = load path true
    let frames = framesFor path
    let mutable diff = None
    let mutable f = 0

    while diff.IsNone && f < frames do
        (slow :> IEmulator).RunFrame()
        (fast :> IEmulator).RunFrame()
        f <- f + 1
        let withSave = f % 10 = 0 || f = frames
        let r1, p1, s1 = frameState withSave slow
        let r2, p2, s2 = frameState withSave fast

        if r1 <> r2 then
            diff <- Some $"{f} フレーム目の CPU: {r1} / {r2}"
        elif p1 <> p2 then
            diff <- Some $"{f} フレーム目の音: {p1.Length} / {p2.Length} 標本"
        elif s1 <> s2 then
            diff <- Some $"{f} フレーム目のセーブステート"
        elif (slow :> IEmulator).FrameBuffer <> (fast :> IEmulator).FrameBuffer then
            diff <- Some $"{f} フレーム目の画面"

    diff |> Option.map (fun d -> $"{Path.GetFileName path}: {d}")

[<RomFact("nestest.nes"); Trait("Category", "Rom")>]
let ``APU を追いつき方式で進めても、全 ROM で毎フレームの状態が毎サイクルの道と一致する`` () =
    let roms =
        Directory.GetFiles(TestRomPaths.romsDir (), "*.nes", SearchOption.AllDirectories)
        |> Array.sort

    Assert.True(roms.Length > 0, "ROM が 1 本も無い")

    let diffs = roms |> Array.choose compare

    Assert.True(diffs.Length = 0, String.concat "\n" diffs)
