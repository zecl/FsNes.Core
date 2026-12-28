[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Integration.Emulator.IdleSkipRomTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

let private load (path: string) (idleSkip: bool) : NesEmulator =
    match NesEmulator.LoadRom path with
    | Ok e ->
        e.IdleSkip <- idleSkip
        e
    | Error e -> failwith $"{path}: {e}"

let private state (emu: NesEmulator) =
    let c = NesMachine.cpu emu.Machine
    c.PC, c.A, c.X, c.Y, c.P, c.SP, c.Cycles

[<Theory; Trait("Category", "Rom")>]
[<InlineData("nestest.nes", 1200)>]
[<InlineData("instr_test_v5/all_instrs.nes", 3600)>]
[<InlineData("mmc3_test/4-scanline_timing.nes", 1200)>]
[<InlineData("apu_mixer/dmc.nes", 1200)>]
[<InlineData("apu_mixer/noise.nes", 1200)>]
[<InlineData("apu_test/6-irq_flag_timing.nes", 1200)>]
[<InlineData("apu_test/8-dmc_rates.nes", 1200)>]
let ``早送りのありとなしで、コマごとの CPU・画面・音が同じ`` (rel: string) (frames: int) =
    let path = TestRomPaths.rom rel
    let on = load path true
    let off = load path false
    let mutable stepsOn = 0L
    let mutable stepsOff = 0L

    for frame in 1..frames do
        (on :> IEmulator).RunFrame()
        (off :> IEmulator).RunFrame()
        stepsOn <- stepsOn + int64 on.LastSteps
        stepsOff <- stepsOff + int64 off.LastSteps

        if state on <> state off then
            failwith $"{rel}: {frame} コマ目の CPU が食い違った。あり {state on} / なし {state off}"

        Assert.True(((on :> IEmulator).DrainAudio() = (off :> IEmulator).DrainAudio()), $"{rel}: {frame} コマ目の音が食い違った")

        Assert.True(((on :> IEmulator).FrameBuffer = (off :> IEmulator).FrameBuffer), $"{rel}: {frame} コマ目の画面が食い違った")

    Assert.True(stepsOn < stepsOff, $"{rel}: 早送りが 1 回も起きていない（あり {stepsOn} / なし {stepsOff} 命令）")
