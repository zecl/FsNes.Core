module FsNes.Core.Tests.Integration.Cpu.InstrTestV3Tests

open Xunit
open FsNes.Core.Tests.Support

// 出典: christopherpow/nes-test-roms の instr_test-v3 と nes_instr_test。どちらも $6000 = 0 が通過。
let private check (rom: string) =
    let result = BlarggPpuRunner.run (TestRomPaths.rom rom) 60_000_000

    Assert.True(
        result.ExitCode = 0 && not result.TimedOut,
        $"{rom}: exit={result.ExitCode} steps={result.Steps} timedout={result.TimedOut} msg=[{result.Message}]"
    )

[<Theory; Trait("Category", "Rom")>]
[<InlineData("all_instrs.nes")>]
[<InlineData("official_only.nes")>]
[<InlineData("rom_singles/01-implied.nes")>]
[<InlineData("rom_singles/02-immediate.nes")>]
[<InlineData("rom_singles/03-zero_page.nes")>]
[<InlineData("rom_singles/04-zp_xy.nes")>]
[<InlineData("rom_singles/05-absolute.nes")>]
[<InlineData("rom_singles/06-abs_xy.nes")>]
[<InlineData("rom_singles/07-ind_x.nes")>]
[<InlineData("rom_singles/08-ind_y.nes")>]
[<InlineData("rom_singles/09-branches.nes")>]
[<InlineData("rom_singles/10-stack.nes")>]
[<InlineData("rom_singles/11-jmp_jsr.nes")>]
[<InlineData("rom_singles/12-rts.nes")>]
[<InlineData("rom_singles/13-rti.nes")>]
[<InlineData("rom_singles/14-brk.nes")>]
[<InlineData("rom_singles/15-special.nes")>]
let ``instr_test-v3 が通過する`` (rom: string) = check $"instr_test_v3/{rom}"

[<Theory; Trait("Category", "Rom")>]
[<InlineData("01-implied.nes")>]
[<InlineData("02-immediate.nes")>]
[<InlineData("03-zero_page.nes")>]
[<InlineData("04-zp_xy.nes")>]
[<InlineData("05-absolute.nes")>]
[<InlineData("06-abs_xy.nes")>]
[<InlineData("07-ind_x.nes")>]
[<InlineData("08-ind_y.nes")>]
[<InlineData("09-branches.nes")>]
[<InlineData("10-stack.nes")>]
[<InlineData("11-special.nes")>]
let ``nes_instr_test が通過する`` (rom: string) =
    check $"nes_instr_test/rom_singles/{rom}"
