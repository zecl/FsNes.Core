module FsNes.Core.Tests.Integration.Ppu.VblNmiTimingTests

open Xunit
open FsNes.Core.Tests.Support
open FsUnit.Xunit
open FsNes.Core.Tests.Support.VblNmiTimingRunner

// 出典: blargg vbl_nmi_timing（christopherpow/nes-test-roms）。$6000 は使わず、$F8 = 1 が通過、2 以上は README の失敗の番号。

[<Literal>]
let private MaxSteps = 5_000_000

let private assertPass (result: VblNmiResult) =
    let diag =
        $"F8=$%02X{result.F8} PC=$%04X{result.PC} steps={result.Steps} hang={result.HangDetected} timedOut={result.TimedOut}"

    Assert.True(not result.TimedOut, $"timed out: {diag}")
    Assert.True(result.HangDetected, $"no hang detected: {diag}")
    Assert.True(result.F8 = 1uy, $"expected F8=$01 (pass) but got: {diag}")

let private runRom (filename: string) =
    assertPass (run (vblNmiTimingRomPath filename) MaxSteps)

[<RomFact("vbl_nmi_timing/1.frame_basics.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 1.frame_basics が通過する`` () = runRom "1.frame_basics.nes"

[<RomFact("vbl_nmi_timing/2.vbl_timing.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 2.vbl_timing が通過する`` () = runRom "2.vbl_timing.nes"

[<RomFact("vbl_nmi_timing/3.even_odd_frames.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 3.even_odd_frames が通過する`` () = runRom "3.even_odd_frames.nes"

[<RomFact("vbl_nmi_timing/4.vbl_clear_timing.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 4.vbl_clear_timing が通過する`` () = runRom "4.vbl_clear_timing.nes"

[<RomFact("vbl_nmi_timing/5.nmi_suppression.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 5.nmi_suppression が通過する`` () = runRom "5.nmi_suppression.nes"

[<RomFact("vbl_nmi_timing/6.nmi_disable.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 6.nmi_disable が通過する`` () = runRom "6.nmi_disable.nes"

[<RomFact("vbl_nmi_timing/7.nmi_timing.nes"); Trait("Category", "Rom")>]
let ``vbl_nmi_timing 7.nmi_timing が通過する`` () = runRom "7.nmi_timing.nes"
