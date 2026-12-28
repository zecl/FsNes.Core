module FsNes.Core.Tests.Integration.Ppu.BlarggPpuTests

open Xunit
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggPpuRunner

// 出典: blargg の oam_read・oam_stress・sprite_hit_tests・sprite_overflow_tests（christopherpow/nes-test-roms）。
// oam_* は $6000 = 0 が通過、sprite_* は $6000 を書かず、画面に PASSED か FAILED を出す。

// oam_stress は約 1640 万ステップかかる
[<Literal>]
let private MaxSteps = 25_000_000

let private assertPass (romName: string) (result: BlarggRunResult) =
    let diag =
        $"ROM={romName} ExitCode={result.ExitCode} Steps={result.Steps} TimedOut={result.TimedOut} Msg=[{result.Message.Trim()}]"

    Assert.True(not result.TimedOut, $"timed out: {diag}")
    Assert.True(result.ExitCode = 0, $"expected ExitCode=0 (pass): {diag}")

/// 通らない ROM が、いまどこまで進むかを固定する。節の番号は ROM の間で重なるので、header で ROM も見分ける。
let private assertKnownGapPin
    (romName: string)
    (expectedExit: int)
    (header: string)
    (failedTag: string)
    (result: BlarggRunResult)
    =
    let diag =
        $"ROM={romName} ExitCode={result.ExitCode} Steps={result.Steps} TimedOut={result.TimedOut} Msg=[{result.Message.Trim()}]"

    Assert.True(result.ExitCode = expectedExit, $"expected ExitCode={expectedExit} (known gap pin): {diag}")
    Assert.True(result.Message.Contains header, $"header not found [{header}]: {diag}")
    Assert.True(result.Message.Contains failedTag, $"failedTag not found [{failedTag}]: {diag}")

[<RomFact("oam_read/oam_read.nes"); Trait("Category", "Rom")>]
let ``blargg oam_read が通過する`` () =
    let r = run (oamReadRomPath ()) MaxSteps
    assertPass "oam_read.nes" r

[<RomFact("oam_stress/oam_stress.nes"); Trait("Category", "Rom")>]
let ``blargg oam_stress が通過する`` () =
    let r = run (oamStressRomPath ()) MaxSteps
    assertPass "oam_stress.nes" r

[<RomFact("sprite_hit_tests/01.basics.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 01-basics が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "01.basics.nes") MaxSteps
    assertPass "01.basics.nes" r

[<RomFact("sprite_hit_tests/02.alignment.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 02-alignment が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "02.alignment.nes") MaxSteps
    assertPass "02.alignment.nes" r

[<RomFact("sprite_hit_tests/03.corners.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 03-corners が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "03.corners.nes") MaxSteps
    assertPass "03.corners.nes" r

[<RomFact("sprite_hit_tests/04.flip.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 04-flip が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "04.flip.nes") MaxSteps
    assertPass "04.flip.nes" r

[<RomFact("sprite_hit_tests/05.left_clip.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 05-left_clip が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "05.left_clip.nes") MaxSteps
    assertPass "05.left_clip.nes" r

[<RomFact("sprite_hit_tests/06.right_edge.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 06-right_edge が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "06.right_edge.nes") MaxSteps
    assertPass "06.right_edge.nes" r

// OAM DMA が 513 / 514 サイクルより短いと、ROM が Mask を $00 にするのが hit より先になって落ちる。
[<RomFact("sprite_hit_tests/07.screen_bottom.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 07-screen_bottom が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "07.screen_bottom.nes") MaxSteps
    assertPass "07.screen_bottom.nes" r

[<RomFact("sprite_hit_tests/08.double_height.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 08-double_height が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "08.double_height.nes") MaxSteps
    assertPass "08.double_height.nes" r

[<RomFact("sprite_hit_tests/09.timing_basics.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 09-timing_basics が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "09.timing_basics.nes") MaxSteps
    assertPass "09.timing_basics.nes" r

[<RomFact("sprite_hit_tests/10.timing_order.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 10-timing_order が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "10.timing_order.nes") MaxSteps
    assertPass "10.timing_order.nes" r

[<RomFact("sprite_hit_tests/11.edge_timing.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_hit 11-edge_timing が通過する`` () =
    let r = runUntilHang (spriteHitRomPath "11.edge_timing.nes") MaxSteps
    assertPass "11.edge_timing.nes" r

[<RomFact("sprite_overflow_tests/1.Basics.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_overflow 1-Basics が通過する`` () =
    let r = runUntilHang (spriteOverflowRomPath "1.Basics.nes") MaxSteps
    assertPass "1.Basics.nes" r

[<RomFact("sprite_overflow_tests/2.Details.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_overflow 2-Details が通過する`` () =
    let r = runUntilHang (spriteOverflowRomPath "2.Details.nes") MaxSteps
    assertPass "2.Details.nes" r

[<RomFact("sprite_overflow_tests/3.Timing.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_overflow 3-Timing が通過する`` () =
    let r = runUntilHang (spriteOverflowRomPath "3.Timing.nes") MaxSteps
    assertPass "3.Timing.nes" r

[<RomFact("sprite_overflow_tests/4.Obscure.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_overflow 4-Obscure が通過する`` () =
    let r = runUntilHang (spriteOverflowRomPath "4.Obscure.nes") MaxSteps
    assertPass "4.Obscure.nes" r

[<RomFact("sprite_overflow_tests/5.Emulator.nes"); Trait("Category", "Rom")>]
let ``blargg sprite_overflow 5-Emulator が通過する`` () =
    let r = runUntilHang (spriteOverflowRomPath "5.Emulator.nes") MaxSteps
    assertPass "5.Emulator.nes" r
