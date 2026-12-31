# FsNes.Core

![FsNes.Core: blazing fast, accurate NES / Famicom core in F#](docs/images/banner.svg)

[日本語](README.ja.md)

[![CI](https://github.com/zecl/FsNes.Core/actions/workflows/build-and-test.yml/badge.svg)](https://github.com/zecl/FsNes.Core/actions)
[![license MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE)
[![NuGet version](https://img.shields.io/nuget/v/FsNes.Core)](https://www.nuget.org/packages/FsNes.Core)
[![.NET 11](https://img.shields.io/badge/.NET-11-512bd4)](https://dotnet.microsoft.com/)

[![TASVideos 156/156](https://img.shields.io/badge/TASVideos-156%2F156-brightgreen)](#accuracy)
[![AccuracyCoin 147/147](https://img.shields.io/badge/AccuracyCoin-147%2F147-brightgreen)](#accuracy)
[![Holy Mapperel 40/40](https://img.shields.io/badge/Holy_Mapperel-40%2F40-brightgreen)](#accuracy)
[![mappers 67](https://img.shields.io/badge/mappers-67-blue)](#whats-implemented)

<!-- TODO: check that the CI and NuGet badges show up once the public repo and the package exist -->

A blazing fast, accurate NES / Famicom emulator core written in F#.

[Install](#install) · [Quick start](#quick-start) · [Use it from C#](#use-it-from-c) · [RetroArch core](#retroarch-core)

![One F# core runs on .NET, in C# apps, in the browser, in RetroArch and in your own tools](docs/images/one-core.svg)

Play it in your browser: **[zecl.dev](https://zecl.dev/en/works/fs-nes-emulator/play/)**

<a href="https://zecl.dev/en/works/fs-nes-emulator/play/"><img src="docs/images/browser-play.gif" width="380" alt="FsNes.Core running in the browser. Mario grabs a mushroom in World 1-1 while a piano keyboard lights up with the music"></a>

## Why FsNes.Core

- **Blazing fast**: about **45 µs per frame** while playing World 1-1 of *Super Mario Bros.* (.NET 11 JIT, core only, no drawing to a screen). That is about **22,000 frames per second**, or **370 times** the 60 fps a game needs. See [Benchmarks](#benchmarks) for how it was measured.
- **Accurate**: passes all 156 TASVideos accuracy tests, all 147 AccuracyCoin items and all 40 Holy Mapperel ROMs (see [Accuracy](#accuracy)).
- **Easy to build on**: hook up video, sound and input, and you have your own NES emulator. See the small [C# sample](samples/FsNes.Sample.CSharp).
- **Build tools too**: debuggers, a piano keyboard that lights up with the music, and more can be built on the core (see [What you can build](#what-you-can-build)).
- **Plays NES music files**: load an `.nsf` file (music taken from a NES / Famicom game) with `LoadNsf` and listen to it on its own, including the extra sound chips some cartridges had (VRC6, VRC7, Namco 163, Sunsoft 5B).
- **Pure F#**: no native dependencies. Runs on .NET 11 (JIT / NativeAOT) and in the browser via Fable.
- **Works from C#**: a C#-friendly API is in the same package (see [Use it from C#](#use-it-from-c)).
- **Runs in RetroArch**: the same core also builds as a native libretro core with .NET NativeAOT (see [RetroArch core](#retroarch-core)).
- **Used in a real emulator**: it is the core of a playable emulator with online play and spectating. Those features live outside the core, but because each frame is so fast to compute, rollback (stepping back and re-running frames when the other player's input arrives late) works without stalling the game. <!-- TODO: link once public -->

![Two ideas behind FsNes.Core. 1: every cartridge board is one case of an F# type, so the compiler points out a board you missed. 2: the CPU runs ahead, and the PPU and APU catch up in one go when it matters](docs/images/how-it-works.svg)

## Benchmarks

Core-only benchmark (CPU + PPU + APU, no rendering to screen). Time per frame in microseconds (1,000 µs = 1 ms). At 60 fps, a game has about 16,700 µs per frame.

| ROM | JIT (µs/frame) | NativeAOT (µs/frame) | JavaScript on Node (µs/frame) |
| --- | --- | --- | --- |
| *Super Mario Bros.*, playing World 1-1 | **45** | 57 | 1,430 |
| `nestest.nes` | 6.0 | 8.3 | 1,250 |
| `instr_test_v5/all_instrs.nes` | 42 | 50 | 1,210 |
| `mmc3_test/4-scanline_timing.nes` | 1.6 | 1.7 | 1,210 |
| `apu_mixer/dmc.nes` | 4.7 | 5.9 | 1,140 |

- **How the numbers were picked**: each run times 3,000 frames in chunks of 250 and takes the median chunk. The table shows the median of 10 runs. The “about 45 µs” at the top is the JIT number for *Super Mario Bros.*
- **JIT and NativeAOT**: the JIT keeps optimizing the busiest code while it runs, so it is faster than NativeAOT in every row of this table. The RetroArch core uses NativeAOT.
- **What is skipped**: the .NET builds fast-forward loops where the game is only waiting, and don't redraw lines that haven't changed. The screens of the four test ROMs hardly move, so they run much faster than a real game. The JavaScript build does neither.
- ***Super Mario Bros.***: frames 320 to 3,319, played with recorded button presses. The ROM and the recording are not included, so you can't reproduce this row from this repository.
- **Measured on**: Ryzen 9 8945HS (8 cores, 16 threads), 32 GB of memory, Windows 11 Pro, .NET SDK 11.0.101, Node.js 24.13.1, at commit `e9e7eda`.

How to run it (the four test ROMs above are the default set; get them with the fetch script under [Build and test](#build-and-test)):

```sh
# JIT
dotnet run --project src/FsNes.Core.Bench -c Release -- --cpu 2 --preheat 10

# NativeAOT
dotnet publish src/FsNes.Core.Bench -c Release -r linux-x64 -p:PublishAot=true -o out/bench
out/bench/fsnes-bench --cpu 2
```

Options: `--warmup` (default 600 frames), `--frames` (default 3000), `--chunk` (default 250), `--cpu` (pin to one core), `--preheat` (default 2: extra runs before timing, so the JIT has finished optimizing), `--load` (also times loading a save state). Output is TSV, one row per ROM. The table above uses `medianChunkNs` (in nanoseconds). The output also has the frame and audio hashes, so you can check a speed change didn't change behaviour. The browser (Fable) build has its own runner, `node tools/fable-parity/build/BenchJs.js`. Details are in [`tools/bench/README.md`](tools/bench/README.md).

Every pull request that touches the core, the benchmark or the shared build settings runs an A/B/B/A benchmark against its base. It fails if any ROM gets more than 10 % slower, if instructions per frame grow by more than 1 %, or if memory allocation grows by more than 8 bytes per frame.

## Accuracy

Every result, one row per test.

| Suite | Passed |
| --- | --- |
| TASVideos [NESAccuracyTests](https://tasvideos.org/EmulatorResources/NESAccuracyTests) | **156 / 156** |
| [AccuracyCoin](https://github.com/100thCoin/AccuracyCoin) (ROM `49387b0`) | **147 / 147** (every item that gives a verdict) |
| [Holy Mapperel](https://github.com/pinobatch/holy-mapperel) 0.02 (mapper tests) | **40 / 40** |
| [little-things-nes](https://github.com/pinobatch/little-things-nes) 20.10, mapper tests with a known answer | **11 / 11** |

<details>
<summary>All 156 TASVideos tests</summary>

| Folder | ROM | Result | Checked in |
| --- | --- | --- | --- |
| `cpu_exec_space` | `test_cpu_exec_space_apu` | ✅ Pass | CI |
| `cpu_exec_space` | `test_cpu_exec_space_ppuio` | ✅ Pass | CI |
| `other` | `nestest` | ✅ Pass | CI |
| `apu_mixer` | `dmc` | ✅ Pass | CI |
| `apu_mixer` | `noise` | ✅ Pass | CI |
| `apu_mixer` | `square` | ✅ Pass | CI |
| `apu_mixer` | `triangle` | ✅ Pass | CI |
| `apu_reset` | `4015_cleared` | ✅ Pass | CI |
| `apu_reset` | `4017_timing` | ✅ Pass | CI |
| `apu_reset` | `4017_written` | ✅ Pass | CI |
| `apu_reset` | `irq_flag_cleared` | ✅ Pass | CI |
| `apu_reset` | `len_ctrs_enabled` | ✅ Pass | CI |
| `apu_reset` | `works_immediately` | ✅ Pass | CI |
| `apu_test` | `1-len_ctr` | ✅ Pass | CI |
| `apu_test` | `2-len_table` | ✅ Pass | CI |
| `apu_test` | `3-irq_flag` | ✅ Pass | CI |
| `apu_test` | `4-jitter` | ✅ Pass | CI |
| `apu_test` | `5-len_timing` | ✅ Pass | CI |
| `apu_test` | `6-irq_flag_timing` | ✅ Pass | CI |
| `apu_test` | `7-dmc_basics` | ✅ Pass | CI |
| `apu_test` | `8-dmc_rates` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `01.len_ctr` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `02.len_table` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `03.irq_flag` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `04.clock_jitter` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `05.len_timing_mode0` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `06.len_timing_mode1` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `07.irq_flag_timing` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `08.irq_timing` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `09.reset_timing` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `10.len_halt_timing` | ✅ Pass | CI |
| `blargg_apu_2005.07.30` | `11.len_reload_timing` | ✅ Pass | CI |
| `dmc_dma_during_read4` | `dma_2007_read` | ✅ Pass | CI |
| `dmc_dma_during_read4` | `dma_2007_write` | ✅ Pass | CI |
| `dmc_dma_during_read4` | `dma_4016_read` | ✅ Pass | CI |
| `dmc_dma_during_read4` | `double_2007_read` | ✅ Pass | CI |
| `dmc_dma_during_read4` | `read_write_2007` | ✅ Pass | CI |
| `dmc_tests` | `buffer_retained` | ✅ Pass | CI |
| `dmc_tests` | `latency` | ✅ Pass | CI |
| `dmc_tests` | `status_irq` | ✅ Pass | CI |
| `dmc_tests` | `status` | ✅ Pass | CI |
| `dpcmletterbox` | `dpcmletterbox` | ✅ Pass | CI |
| `read_joy3` | `test_buttons` | ✅ Pass | CI |
| `read_joy3` | `thorough_test` | ✅ Pass | CI |
| `sprdma_and_dmc_dma` | `sprdma_and_dmc_dma_512` | ✅ Pass | CI |
| `sprdma_and_dmc_dma` | `sprdma_and_dmc_dma` | ✅ Pass | CI |
| `volume_tests` | `volumes` | ✅ Pass | CI |
| `blargg_nes_cpu_test5` | `cpu` | ✅ Pass | CI |
| `blargg_nes_cpu_test5` | `official` | ✅ Pass | CI |
| `branch_timing_tests` | `1.Branch_Basics` | ✅ Pass | CI |
| `branch_timing_tests` | `2.Backward_Branch` | ✅ Pass | CI |
| `branch_timing_tests` | `3.Forward_Branch` | ✅ Pass | CI |
| `cpu_dummy_reads` | `cpu_dummy_reads` | ✅ Pass | CI |
| `cpu_dummy_writes` | `cpu_dummy_writes_oam` | ✅ Pass | CI |
| `cpu_dummy_writes` | `cpu_dummy_writes_ppumem` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `cpu_interrupts` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `1-cli_latency` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `2-nmi_and_brk` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `3-nmi_and_irq` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `4-irq_and_dma` | ✅ Pass | CI |
| `cpu_interrupts_v2` | `5-branch_delays_irq` | ✅ Pass | CI |
| `cpu_reset` | `ram_after_reset` | ✅ Pass | CI |
| `cpu_reset` | `registers` | ✅ Pass | CI |
| `cpu_timing_test6` | `cpu_timing_test` | ✅ Pass | CI |
| `instr_misc` | `instr_misc` | ✅ Pass | CI |
| `instr_test-v3` | `01-implied` | ✅ Pass | CI |
| `instr_test-v3` | `02-immediate` | ✅ Pass | CI |
| `instr_test-v3` | `03-zero_page` | ✅ Pass | CI |
| `instr_test-v3` | `04-zp_xy` | ✅ Pass | CI |
| `instr_test-v3` | `05-absolute` | ✅ Pass | CI |
| `instr_test-v3` | `06-abs_xy` | ✅ Pass | CI |
| `instr_test-v3` | `07-ind_x` | ✅ Pass | CI |
| `instr_test-v3` | `08-ind_y` | ✅ Pass | CI |
| `instr_test-v3` | `09-branches` | ✅ Pass | CI |
| `instr_test-v3` | `10-stack` | ✅ Pass | CI |
| `instr_test-v3` | `11-jmp_jsr` | ✅ Pass | CI |
| `instr_test-v3` | `12-rts` | ✅ Pass | CI |
| `instr_test-v3` | `13-rti` | ✅ Pass | CI |
| `instr_test-v3` | `14-brk` | ✅ Pass | CI |
| `instr_test-v3` | `15-special` | ✅ Pass | CI |
| `instr_test-v3` | `all_instrs` | ✅ Pass | CI |
| `instr_test-v3` | `official_only` | ✅ Pass | CI |
| `nes_instr_test` | `01-implied` | ✅ Pass | CI |
| `nes_instr_test` | `02-immediate` | ✅ Pass | CI |
| `nes_instr_test` | `03-zero_page` | ✅ Pass | CI |
| `nes_instr_test` | `04-zp_xy` | ✅ Pass | CI |
| `nes_instr_test` | `05-absolute` | ✅ Pass | CI |
| `nes_instr_test` | `06-abs_xy` | ✅ Pass | CI |
| `nes_instr_test` | `07-ind_x` | ✅ Pass | CI |
| `nes_instr_test` | `08-ind_y` | ✅ Pass | CI |
| `nes_instr_test` | `09-branches` | ✅ Pass | CI |
| `nes_instr_test` | `10-stack` | ✅ Pass | CI |
| `nes_instr_test` | `11-special` | ✅ Pass | CI |
| `instr_timing` | `instr_timing` | ✅ Pass | CI |
| `mmc3_irq_tests` | `1.Clocking` | ✅ Pass | CI |
| `mmc3_irq_tests` | `2.Details` | ✅ Pass | CI |
| `mmc3_irq_tests` | `3.A12_clocking` | ✅ Pass | CI |
| `mmc3_irq_tests` | `4.Scanline_timing` | ✅ Pass | CI |
| `mmc3_irq_tests` | `5.MMC3_rev_A` | ✅ Pass | CI |
| `mmc3_irq_tests` | `6.MMC3_rev_B` | ✅ Pass | CI |
| `mmc3_test` | `1-clocking` | ✅ Pass | CI |
| `mmc3_test` | `2-details` | ✅ Pass | CI |
| `mmc3_test` | `3-A12_clocking` | ✅ Pass | CI |
| `mmc3_test` | `4-scanline_timing` | ✅ Pass | CI |
| `mmc3_test` | `5-MMC3` | ✅ Pass | CI |
| `mmc3_test` | `6-MMC6` | ✅ Pass | CI |
| `exram` | `mmc5exram` | ✅ Pass | CI |
| `blargg_ppu_tests_2005.09.15b` | `palette_ram` | ✅ Pass | CI |
| `blargg_ppu_tests_2005.09.15b` | `power_up_palette` | ✅ Pass | CI |
| `blargg_ppu_tests_2005.09.15b` | `sprite_ram` | ✅ Pass | CI |
| `blargg_ppu_tests_2005.09.15b` | `vbl_clear_time` | ✅ Pass | CI |
| `blargg_ppu_tests_2005.09.15b` | `vram_access` | ✅ Pass | CI |
| `oam_read` | `oam_read` | ✅ Pass | CI |
| `oam_stress` | `oam_stress` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `01.basics` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `02.alignment` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `03.corners` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `04.flip` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `05.left_clip` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `06.right_edge` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `07.screen_bottom` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `08.double_height` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `09.timing_basics` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `10.timing_order` | ✅ Pass | CI |
| `sprite_hit_tests_2005.10.05` | `11.edge_timing` | ✅ Pass | CI |
| `sprite_overflow_tests` | `1.Basics` | ✅ Pass | CI |
| `sprite_overflow_tests` | `2.Details` | ✅ Pass | CI |
| `sprite_overflow_tests` | `3.Timing` | ✅ Pass | CI |
| `sprite_overflow_tests` | `4.Obscure` | ✅ Pass | CI |
| `sprite_overflow_tests` | `5.Emulator` | ✅ Pass | CI |
| `full_palette` | `flowing_palette` | ✅ Pass | CI |
| `full_palette` | `full_palette_smooth` | ✅ Pass | CI |
| `scanline` | `scanline` | ✅ Pass | CI |
| `nmi_sync` | `demo_ntsc` | ✅ Pass | CI |
| `ppu_open_bus` | `ppu_open_bus` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `01-vbl_basics` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `02-vbl_set_time` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `03-vbl_clear_time` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `04-nmi_control` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `05-nmi_timing` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `06-suppression` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `07-nmi_on_timing` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `08-nmi_off_timing` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `09-even_odd_frames` | ✅ Pass | CI |
| `ppu_vbl_nmi` | `10-even_odd_timing` | ✅ Pass | CI |
| `scrolltest` | `scroll` | ✅ Pass | CI |
| `vbl_nmi_timing` | `1.frame_basics` | ✅ Pass | CI |
| `vbl_nmi_timing` | `2.vbl_timing` | ✅ Pass | CI |
| `vbl_nmi_timing` | `3.even_odd_frames` | ✅ Pass | CI |
| `vbl_nmi_timing` | `4.vbl_clear_timing` | ✅ Pass | CI |
| `vbl_nmi_timing` | `5.nmi_suppression` | ✅ Pass | CI |
| `vbl_nmi_timing` | `6.nmi_disable` | ✅ Pass | CI |
| `vbl_nmi_timing` | `7.nmi_timing` | ✅ Pass | CI |
| `full_nes_palette` | `full_nes_palette` | ✅ Pass | CI |
| `PaddleTest3` | `PaddleTest3` | ✅ Pass | CI |
| `tvpassfail` | `tv` | ✅ Pass | CI of the desktop emulator (NTSC view on) |

</details>

<details>
<summary>All 147 AccuracyCoin items</summary>

The test presses Start in the ROM's menu, runs every item, and reads each item's result byte. 147 items give a verdict, and all 147 pass. The 5 Power On State items only print values and have no verdict.

| Page | Item | Result |
| --- | --- | --- |
| CPU Behavior | `ROM is not writable` | ✅ Pass |
| CPU Behavior | `RAM Mirroring` | ✅ Pass |
| CPU Behavior | `PC Wraparound` | ✅ Pass |
| CPU Behavior | `The Decimal Flag` | ✅ Pass |
| CPU Behavior | `The B Flag` | ✅ Pass |
| CPU Behavior | `Dummy read cycles` | ✅ Pass |
| CPU Behavior | `Dummy write cycles` | ✅ Pass |
| CPU Behavior | `Open Bus` | ✅ Pass |
| CPU Behavior | `All NOP instructions` | ✅ Pass |
| Addressing mode wraparound | `Absolute Indexed` | ✅ Pass |
| Addressing mode wraparound | `Zero Page Indexed` | ✅ Pass |
| Addressing mode wraparound | `Indirect` | ✅ Pass |
| Addressing mode wraparound | `Indirect, X` | ✅ Pass |
| Addressing mode wraparound | `Indirect, Y` | ✅ Pass |
| Addressing mode wraparound | `Relative` | ✅ Pass |
| Unofficial Instructions: SLO | `$03 SLO Indirect,X` | ✅ Pass |
| Unofficial Instructions: SLO | `$07 SLO Zero Page` | ✅ Pass |
| Unofficial Instructions: SLO | `$0F SLO Absolute` | ✅ Pass |
| Unofficial Instructions: SLO | `$13 SLO Indirect,Y` | ✅ Pass |
| Unofficial Instructions: SLO | `$17 SLO Zero Page,X` | ✅ Pass |
| Unofficial Instructions: SLO | `$1B SLO Absolute,Y` | ✅ Pass |
| Unofficial Instructions: SLO | `$1F SLO Absolute,X` | ✅ Pass |
| Unofficial Instructions: RLA | `$23 RLA Indirect,X` | ✅ Pass |
| Unofficial Instructions: RLA | `$27 RLA Zero Page` | ✅ Pass |
| Unofficial Instructions: RLA | `$2F RLA Absolute` | ✅ Pass |
| Unofficial Instructions: RLA | `$33 RLA Indirect,Y` | ✅ Pass |
| Unofficial Instructions: RLA | `$37 RLA Zero Page,X` | ✅ Pass |
| Unofficial Instructions: RLA | `$3B RLA Absolute,Y` | ✅ Pass |
| Unofficial Instructions: RLA | `$3F RLA Absolute,X` | ✅ Pass |
| Unofficial Instructions: SRE | `$43 SRE Indirect,X` | ✅ Pass |
| Unofficial Instructions: SRE | `$47 SRE Zero Page` | ✅ Pass |
| Unofficial Instructions: SRE | `$4F SRE Absolute` | ✅ Pass |
| Unofficial Instructions: SRE | `$53 SRE Indirect,Y` | ✅ Pass |
| Unofficial Instructions: SRE | `$57 SRE Zero Page,X` | ✅ Pass |
| Unofficial Instructions: SRE | `$5B SRE Absolute,Y` | ✅ Pass |
| Unofficial Instructions: SRE | `$5F SRE Absolute,X` | ✅ Pass |
| Unofficial Instructions: RRA | `$63 RRA Indirect,X` | ✅ Pass |
| Unofficial Instructions: RRA | `$67 RRA Zero Page` | ✅ Pass |
| Unofficial Instructions: RRA | `$6F RRA Absolute` | ✅ Pass |
| Unofficial Instructions: RRA | `$73 RRA Indirect,Y` | ✅ Pass |
| Unofficial Instructions: RRA | `$77 RRA Zero Page,X` | ✅ Pass |
| Unofficial Instructions: RRA | `$7B RRA Absolute,Y` | ✅ Pass |
| Unofficial Instructions: RRA | `$7F RRA Absolute,X` | ✅ Pass |
| Unofficial Instructions: *AX | `$83 SAX Indirect,X` | ✅ Pass |
| Unofficial Instructions: *AX | `$87 SAX Zero Page` | ✅ Pass |
| Unofficial Instructions: *AX | `$8F SAX Absolute` | ✅ Pass |
| Unofficial Instructions: *AX | `$97 SAX Zero Page,Y` | ✅ Pass |
| Unofficial Instructions: *AX | `$A3 LAX Indirect,X` | ✅ Pass |
| Unofficial Instructions: *AX | `$A7 LAX Zero Page` | ✅ Pass |
| Unofficial Instructions: *AX | `$AF LAX Absolute` | ✅ Pass |
| Unofficial Instructions: *AX | `$B3 LAX Indirect,Y` | ✅ Pass |
| Unofficial Instructions: *AX | `$B7 LAX Zero Page,Y` | ✅ Pass |
| Unofficial Instructions: *AX | `$BF LAX Absolute,Y` | ✅ Pass |
| Unofficial Instructions: DCP | `$C3 DCP Indirect,X` | ✅ Pass |
| Unofficial Instructions: DCP | `$C7 DCP Zero Page` | ✅ Pass |
| Unofficial Instructions: DCP | `$CF DCP Absolute` | ✅ Pass |
| Unofficial Instructions: DCP | `$D3 DCP Indirect,Y` | ✅ Pass |
| Unofficial Instructions: DCP | `$D7 DCP Zero Page,X` | ✅ Pass |
| Unofficial Instructions: DCP | `$DB DCP Absolute,Y` | ✅ Pass |
| Unofficial Instructions: DCP | `$DF DCP Absolute,X` | ✅ Pass |
| Unofficial Instructions: ISC | `$E3 ISC Indirect,X` | ✅ Pass |
| Unofficial Instructions: ISC | `$E7 ISC Zero Page` | ✅ Pass |
| Unofficial Instructions: ISC | `$EF ISC Absolute` | ✅ Pass |
| Unofficial Instructions: ISC | `$F3 ISC Indirect,Y` | ✅ Pass |
| Unofficial Instructions: ISC | `$F7 ISC Zero Page,X` | ✅ Pass |
| Unofficial Instructions: ISC | `$FB ISC Absolute,Y` | ✅ Pass |
| Unofficial Instructions: ISC | `$FF ISC Absolute,X` | ✅ Pass |
| Unofficial Instructions: SH* | `$93 SHA Indirect,Y` | ✅ Pass |
| Unofficial Instructions: SH* | `$9F SHA Absolute,Y` | ✅ Pass |
| Unofficial Instructions: SH* | `$9B SHS Absolute,Y` | ✅ Pass |
| Unofficial Instructions: SH* | `$9C SHY Absolute,X` | ✅ Pass |
| Unofficial Instructions: SH* | `$9E SHX Absolute,Y` | ✅ Pass |
| Unofficial Instructions: SH* | `$BB LAE Absolute,Y` | ✅ Pass |
| Unofficial Immediates | `$0B ANC Immediate` | ✅ Pass |
| Unofficial Immediates | `$2B ANC Immediate` | ✅ Pass |
| Unofficial Immediates | `$4B ASR Immediate` | ✅ Pass |
| Unofficial Immediates | `$6B ARR Immediate` | ✅ Pass |
| Unofficial Immediates | `$8B ANE Immediate` | ✅ Pass |
| Unofficial Immediates | `$AB LXA Immediate` | ✅ Pass |
| Unofficial Immediates | `$CB AXS Immediate` | ✅ Pass |
| Unofficial Immediates | `$EB SBC Immediate` | ✅ Pass |
| CPU Interrupts | `Interrupt flag latency` | ✅ Pass |
| CPU Interrupts | `NMI Overlap BRK` | ✅ Pass |
| CPU Interrupts | `NMI Overlap IRQ` | ✅ Pass |
| APU Registers and DMA tests | `DMA + Open Bus` | ✅ Pass |
| APU Registers and DMA tests | `DMA + $2002 Read` | ✅ Pass |
| APU Registers and DMA tests | `DMA + $2007 Read` | ✅ Pass |
| APU Registers and DMA tests | `DMA + $2007 Write` | ✅ Pass |
| APU Registers and DMA tests | `DMA + $4015 Read` | ✅ Pass |
| APU Registers and DMA tests | `DMA + $4016 Read` | ✅ Pass |
| APU Registers and DMA tests | `DMC DMA Bus Conflicts` | ✅ Pass |
| APU Registers and DMA tests | `DMC DMA + OAM DMA` | ✅ Pass |
| APU Registers and DMA tests | `Explicit DMA Abort` | ✅ Pass |
| APU Registers and DMA tests | `Implicit DMA Abort` | ✅ Pass |
| APU Tests | `Length Counter` | ✅ Pass |
| APU Tests | `Length Table` | ✅ Pass |
| APU Tests | `Frame Counter IRQ` | ✅ Pass |
| APU Tests | `Frame Counter 4-step` | ✅ Pass |
| APU Tests | `Frame Counter 5-step` | ✅ Pass |
| APU Tests | `Delta Modulation Channel` | ✅ Pass |
| APU Tests | `APU Register Activation` | ✅ Pass |
| APU Tests | `Controller Strobing` | ✅ Pass |
| APU Tests | `Controller Clocking` | ✅ Pass |
| CPU Behavior 2 | `Instruction Timing` | ✅ Pass |
| CPU Behavior 2 | `Implied Dummy Reads` | ✅ Pass |
| CPU Behavior 2 | `Branch Dummy Reads` | ✅ Pass |
| CPU Behavior 2 | `JSR Edge Cases` | ✅ Pass |
| CPU Behavior 2 | `Internal Data Bus` | ✅ Pass |
| CPU Behavior 2 | `DMA Landing on Write` | ✅ Pass |
| CPU Behavior 2 | `DMC Reload Timing` | ✅ Pass |
| CPU Behavior 2 | `DMC Playback Rate` | ✅ Pass |
| Power On State | `PPU Reset Flag` | — (values only, no verdict) |
| Power On State | `CPU RAM` | — (values only, no verdict) |
| Power On State | `CPU Registers` | — (values only, no verdict) |
| Power On State | `PPU RAM` | — (values only, no verdict) |
| Power On State | `Palette RAM` | — (values only, no verdict) |
| PPU Behavior | `CHR ROM is not writable` | ✅ Pass |
| PPU Behavior | `PPU Register Mirroring` | ✅ Pass |
| PPU Behavior | `PPU Register Open Bus` | ✅ Pass |
| PPU Behavior | `PPU Read Buffer` | ✅ Pass |
| PPU Behavior | `Palette RAM Quirks` | ✅ Pass |
| PPU VBlank Timing | `VBlank beginning` | ✅ Pass |
| PPU VBlank Timing | `VBlank end` | ✅ Pass |
| PPU VBlank Timing | `NMI Control` | ✅ Pass |
| PPU VBlank Timing | `NMI Timing` | ✅ Pass |
| PPU VBlank Timing | `NMI Suppression` | ✅ Pass |
| PPU VBlank Timing | `NMI at VBlank end` | ✅ Pass |
| PPU VBlank Timing | `NMI disabled at VBlank` | ✅ Pass |
| Sprite Evaluation | `Sprite overflow behavior` | ✅ Pass |
| Sprite Evaluation | `Sprite 0 Hit behavior` | ✅ Pass |
| Sprite Evaluation | `$2002 flag timing` | ✅ Pass |
| Sprite Evaluation | `Suddenly Resize Sprite` | ✅ Pass |
| Sprite Evaluation | `Misaligned OAM DMA` | ✅ Pass |
| Sprite Evaluation | `Arbitrary Sprite zero` | ✅ Pass |
| Sprite Evaluation | `Misaligned OAM behavior` | ✅ Pass |
| Sprite Evaluation | `OAM Corruption` | ✅ Pass |
| PPU Misc. | `t Register Quirks` | ✅ Pass |
| PPU Misc. | `Address $2004 behavior` | ✅ Pass |
| PPU Misc. | `INC $4014` | ✅ Pass |
| PPU Misc. | `Rendering Flag Behavior` | ✅ Pass |
| PPU Misc. | `$2007 read w/ rendering` | ✅ Pass |
| PPU Misc. | `$2004 Stress Test` | ✅ Pass |
| PPU Misc. | `$2007 Stress Test` | ✅ Pass |
| Advanced Background Evaluation | `Attributes As Tiles` | ✅ Pass |
| Advanced Background Evaluation | `Stale BG Shift Registers` | ✅ Pass |
| Advanced Background Evaluation | `BG Serial In` | ✅ Pass |
| Advanced Background Evaluation | `ALE + Read` | ✅ Pass |
| Advanced Background Evaluation | `Hybrid Addresses` | ✅ Pass |
| Advanced Sprite Evaluation | `Sprites On Scanline 0` | ✅ Pass |
| Advanced Sprite Evaluation | `Stale Sprite Shift Regs` | ✅ Pass |
| Advanced Sprite Evaluation | `Frozen OAM2 Increment` | ✅ Pass |
| Advanced Sprite Evaluation | `Misaligned OAM2 Address` | ✅ Pass |

</details>

<details>
<summary>All 40 Holy Mapperel ROMs</summary>

| ROM | Mapper | Result |
| --- | --- | --- |
| `M0_P32K_C8K_V` | 0 | ✅ Pass |
| `M0_P32K_CR32K_V` | 0 | ✅ Pass |
| `M0_P32K_CR8K_V` | 0 | ✅ Pass |
| `M1_P128K` | 1 | ✅ Pass |
| `M1_P128K_C128K` | 1 | ✅ Pass |
| `M1_P128K_C128K_S8K` | 1 | ✅ Pass |
| `M1_P128K_C128K_W8K` | 1 | ✅ Pass |
| `M1_P128K_C32K` | 1 | ✅ Pass |
| `M1_P128K_C32K_S8K` | 1 | ✅ Pass |
| `M1_P128K_C32K_W8K` | 1 | ✅ Pass |
| `M1_P128K_CR8K` | 1 | ✅ Pass |
| `M1_P512K_CR8K_S32K` | 1 | ✅ Pass |
| `M1_P512K_CR8K_S8K` | 1 | ✅ Pass |
| `M1_P512K_S32K` | 1 | ✅ Pass |
| `M1_P512K_S8K` | 1 | ✅ Pass |
| `M2_P128K_CR8K_V` | 2 | ✅ Pass |
| `M2_P128K_V` | 2 | ✅ Pass |
| `M3_P32K_C32K_H` | 3 | ✅ Pass |
| `M4_P128K` | 4 | ✅ Pass |
| `M4_P128K_CR32K` | 4 | ✅ Pass |
| `M4_P128K_CR8K` | 4 | ✅ Pass |
| `M4_P256K_C256K` | 4 | ✅ Pass |
| `M7_P128K` | 7 | ✅ Pass |
| `M7_P128K_CR8K` | 7 | ✅ Pass |
| `M9_P128K_C64K` | 9 | ✅ Pass |
| `M10_P128K_C64K_S8K` | 10 | ✅ Pass |
| `M10_P128K_C64K_W8K` | 10 | ✅ Pass |
| `M11_P64K_C64K_V` | 11 | ✅ Pass |
| `M11_P64K_CR32K_V` | 11 | ✅ Pass |
| `M28_P512K` | 28 | ✅ Pass |
| `M28_P512K_CR32K` | 28 | ✅ Pass |
| `M34_P128K_CR8K_H` | 34 | ✅ Pass |
| `M34_P128K_H` | 34 | ✅ Pass |
| `M66_P64K_C16K_V` | 66 | ✅ Pass |
| `M69_P128K_C64K_S8K` | 69 | ✅ Pass |
| `M69_P128K_C64K_W8K` | 69 | ✅ Pass |
| `M78.3_P128K_C64K` | 78.3 | ✅ Pass |
| `M118_P128K_C64K` | 118 | ✅ Pass |
| `M180_P128K_CR8K_H` | 180 | ✅ Pass |
| `M180_P128K_H` | 180 | ✅ Pass |

</details>

How a pass is counted: if a ROM prints its own verdict, we use it. ROMs that only print a CRC are checked against the value in their source. ROMs judged by picture or sound are checked against an answer worked out from the ROM's data or source. `full_nes_palette` was compared by eye with the author's sample image, CI checks that its 448 colours are laid out as expected, and `PaddleTest3` reads 4D–ED where the screen asks for 62–F2. `apu_mixer` `square`, `triangle` and `dmc` ask for near silence between the beeps; a very quiet sound stays, 40–43 dB below the beeps and within 1 dB of what the nesdev mixer formula predicts, so they pass against that formula. They were not compared with a recording from real hardware. Which test file runs which ROM is in [`docs/nes-accuracy-tests.md`](docs/nes-accuracy-tests.md).

Known and not implemented yet: the ADPCM voice of Jaleco JF-13 (mapper 86).

## Install

```sh
dotnet add package FsNes.Core
```

<!-- TODO: NuGet link after publish -->

The package targets `net11.0` and depends only on FSharp.Core and Thoth.Json. It also carries the F# sources under `fable/`, so Fable can compile it to JavaScript.

## Quick start

No game ROMs are included. Bring your own.

```fsharp
open FsNes.Core
open FsNes.Core.Emulator

match NesEmulator.LoadRom "game.nes" with   // or NesEmulator.LoadRomBytes bytes
| Ok emu ->
    let e = emu :> IEmulator
    e.SetInput(0, 0b0000_1000uy)   // player 1 holds Start
    e.RunFrame()
    let pixels: uint32[] = e.FrameBuffer      // 256 x 240
    let samples: int16[] = e.DrainAudio()     // mono, 44100 Hz
    ()
| Error err -> printfn "%A" err               // e.g. UnsupportedMapper 30
```

- **Input**: `SetInput(player, buttons)` takes player `0` (1P) or `1` (2P). One bit per button: bit 0 A, 1 B, 2 Select, 3 Start, 4 Up, 5 Down, 6 Left, 7 Right (`Input.NesButton.bit`). The value stays until you set it again.
- **Picture**: `FrameBuffer` is 256 × 240 `uint32`, row by row from the top left. Treat it as read-only: lines that match the previous frame are not redrawn, so pixels you write may stay. With the default palette a pixel is `0xAARRGGBB`. For red in the low byte (RGBA bytes for a canvas, say), set `ISystemPalette.SystemPalette` to `Array.map Ppu.Palette.toAbgr Ppu.Palette.nesColors` and `ISystemPaletteOrder.RedInLowByte` to `true`, so colour emphasis dims the right channel.
- **Sound**: `DrainAudio()` returns the samples since the last call: mono `int16` at `AudioSampleRate`, which is always 44100. It holds up to 8192 samples (about 11 frames) and drops the oldest when full, so call it every frame.
- **Loading**: `LoadRom path` (.NET only), `LoadRomBytes bytes` and `LoadNsf bytes` return a `Result`. The errors are `Cartridge.INes.INesError` (`FileTooSmall`, `InvalidMagic`, `UnsupportedMapper`, `UnsupportedFormat`, `EmptyPrgRom`, `ChrRomRequired`) and `Cartridge.NsfError` (`NsfTooShort`, `NsfBadMagic`, `NsfNoSongs`, `NsfLoadBelow8000`). If the file does not exist, `LoadRom` throws `FileNotFoundException` instead.

Save states, battery saves, soft reset and peripherals are separate interfaces on the same object: `ISaveState`, `IBatterySave`, `ISoftReset`, `IExpansionInput` (see [`src/FsNes.Core/Emulator/IEmulator.fs`](src/FsNes.Core/Emulator/IEmulator.fs)). The rest of the API and the finer points are in [`docs/usage.md`](docs/usage.md).

## Use it from C#

The same package has a C#-friendly API. You don't need to deal with F# types such as `Result` and `Option`.

```csharp
using FsNes.CSharp;

if (!Nes.TryLoad(File.ReadAllBytes("game.nes"), out var nes, out var error))
{
    Console.WriteLine(error);
    return;
}

// In-game save (battery): load it before the first RunFrame
if (File.Exists("game.sav"))
    nes.LoadBattery(File.ReadAllBytes("game.sav"));

nes.SetInput(0, Buttons.Start);
nes.RunFrame();
var pixels = nes.Frame;           // 256 x 240
var samples = nes.DrainAudio();   // mono, 44100 Hz
```

Save states, battery saves and the Zapper:

```csharp
// Save state
File.WriteAllBytes("game.state", nes.SaveState());
if (!nes.TryLoadState(File.ReadAllBytes("game.state")))
    Console.WriteLine("Could not load this save state.");

// In-game save (battery): write it out on exit
if (nes.TryGetBattery(out var battery))
    File.WriteAllBytes("game.sav", battery);

// Point the Zapper at (128, 120) and pull the trigger
nes.ZapperAttached = true;
nes.SetZapper(128, 120, trigger: true);
nes.RunFrame();   // the game sees the shot in this frame
```

- Each pixel in `Frame` is a `uint`, `0xAARRGGBB`. The next `RunFrame` overwrites them, so call `ToArray()` if you want to keep a frame.
- The Zapper's trigger stays pulled until you pass `trigger: false`.
- `LoadState` throws on a broken save state. `TryLoadState` returns `false` and leaves the current state as it was.
- Combine buttons like `Buttons.A | Buttons.Start`.
- A small playable sample with picture and sound is in [`samples/FsNes.Sample.CSharp`](samples/FsNes.Sample.CSharp) (Silk.NET):

```sh
dotnet run --project samples/FsNes.Sample.CSharp -c Release -- path/to/game.nes
```

## JavaScript (Fable)

Write your front end in F#, reference FsNes.Core, and let Fable compile both. The NuGet package carries the F# sources under `fable/` for this.

FsNes.Core runs in the browser thanks to [Fable](https://fable.io/). Many thanks to everyone who works on it.

```sh
dotnet new tool-manifest
dotnet tool install fable --version 5.28.0
dotnet fable src/YourApp -o build --noCache
```

- Load with `LoadRomBytes`. `LoadRom` takes a file path and is not compiled under Fable.
- Set `<Nullable>disable</Nullable>` in your project. Save states under Fable use Thoth.Json, which clashes with nullness checks.
- Keep `--noCache`: without it, Fable's cache has hung the build in this repo.

To try it in this repo:

```sh
dotnet tool restore
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest
dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache
node tools/fable-parity/build/TraceFrames.js samples/test-roms/nestest.nes 60 frames.txt
```

## What you can build

You can also build tools on the core. `NesEmulator.Machine` lets you read the current state of the CPU, PPU, APU and memory. Everything below has been built and runs on this core (the code is not in this repo).

- **Debugger**: CPU registers and disassembly, viewing and editing memory, watchpoints
- **See inside the picture**: nametables, pattern tables, palettes, sprites, scroll position
- **See the sound**: a piano keyboard that lights up with the notes being played, a piano roll, per-channel waveforms
- **More ways to play**: rewind, input recording and playback, and a search tool that narrows down RAM values

## Project structure

| Path | What's in it |
| --- | --- |
| `src/FsNes.Core` | The emulator core. This is the only NuGet package |
| `src/FsNes.Core.Tests` | Tests. Test-ROM tests are `Category=Rom` |
| `src/FsNes.Core.Bench` | The benchmark (JIT and NativeAOT) |
| `src/FsNes.Libretro.FSharp` | libretro core for RetroArch (NativeAOT) |
| `src/FsNes.Libretro.FSharp.Tests` | Tests for the libretro core |
| `src/FsNes.Core.CSharp.Tests` | Checks the built package from C# |
| `samples/FsNes.Sample.CSharp` | C# sample (picture, sound, keyboard) |
| `tools/bench` | A/B benchmark and instruction-count scripts, and the Fable (JS) benchmark |
| `tools/fable-parity` | Checks that the .NET and Fable (JS) builds behave the same |
| `tools/frame-diff` | Compares picture and sound frame by frame between two versions |
| `docs/sources.md` | Which spec page each value and behaviour comes from |
| `docs/build.md` | Build rules: why the references and file order are as they are |

Inside `src/FsNes.Core`:

| Folder | What's in it |
| --- | --- |
| `Cpu` | 6502 (2A03): official and unofficial opcodes, interrupts, disassembler |
| `Ppu` | 2C02: background and sprite rendering, scrolling, VBlank and NMI, palette |
| `Apu` | Two pulse channels, triangle, noise, DMC, frame counter, mixer |
| `Bus` | CPU memory map, DMA, CPU / PPU sync, cheats |
| `Cartridge` | iNES and NES 2.0 headers, NSF, IPS / BPS patches, header fixes |
| `Mapper` | Mappers, their IRQ counters and expansion audio |
| `Input` | Standard controller and peripherals |
| `Emulator` | `NesMachine` that ties it all together, the public `NesEmulator`, save states, NSF playback |

## What's implemented

- **CPU**: official and unofficial opcodes (except a few unstable ones), per-instruction cycle counts and dummy reads, IRQ and NMI
- **PPU**: dot-based rendering, the odd-frame skipped dot, sprite 0 hit, A12 timing for MMC3
- **APU**: all five channels
- **Expansion audio**: VRC6, VRC7, Namco 163, Sunsoft 5B, MMC5
- **Mappers**: 67, plus NSF: 0, 1, 2, 3, 4, 5, 7, 9, 10, 11, 13, 16, 18, 19, 21, 22, 23, 24, 25, 26, 28, 31, 32, 33, 34, 48, 65, 66, 67, 68, 69, 70, 71, 72, 73, 75, 76, 77, 78, 80, 82, 85, 86, 87, 88, 89, 92, 93, 94, 95, 96, 97, 118, 140, 152, 153, 154, 155, 159, 180, 184, 185, 206, 207, 210, 228, 232
- **ROM formats**: iNES and NES 2.0 headers (including submappers), NSF, IPS / BPS patches
- **Peripherals**: standard controller, Zapper, Arkanoid paddle, Hyper Shot, Oeka Kids tablet, Family BASIC keyboard, the Famicom controller 2 microphone
- **Other**: save states, battery saves (including Bandai's serial EEPROM), Game Genie codes

## RetroArch core

Publishing `src/FsNes.Libretro.FSharp` with NativeAOT gives a core that RetroArch loads.

<p>
  <img src="docs/images/retroarch-game.png" width="38%" alt="A game running on the FsNes.Core core in RetroArch">
  <img src="docs/images/retroarch-core-info.png" width="48%" alt="RetroArch's core information screen: core version 1.0.0, license MIT">
</p>

Linux (x64):

```sh
sudo apt-get install -y clang zlib1g-dev
dotnet restore src/FsNes.Libretro.FSharp -r linux-x64 -p:PublishAot=true
dotnet publish src/FsNes.Libretro.FSharp -r linux-x64 -c Release -p:PublishAot=true --no-restore
```

Pass `-p:PublishAot=true` to `restore` too, or no `.so` comes out.

Windows (x64), after installing Visual Studio's "Desktop development with C++":

```sh
dotnet publish src/FsNes.Libretro.FSharp -r win-x64 -c Release -p:PublishAot=true
```

Then:

- copy `bin/Release/net11.0/<rid>/publish/fsnes_core_libretro.so` (`.dll` on Windows) into RetroArch's `cores/`
- copy `src/FsNes.Libretro.FSharp/fsnes_core_libretro.info` into RetroArch's `info/` (not `cores/`, or the core shows up as Unknown)

## Build and test

Needs the .NET 11 SDK.

```sh
dotnet build src/FsNes.Core
dotnet test src/FsNes.Core.Tests --filter "Category!=Rom"
```

Test ROMs are not in the repo. Fetch them first, then run the ROM tests:

```sh
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full
dotnet build src/FsNes.Core.Tests -c Release
dotnet fsi .github/scripts/ci/run-rom-tests.fsx all
```

## Sources

Implementation notes and the specs behind them (mostly the [NESdev Wiki](https://www.nesdev.org/wiki/)) are in [`docs/sources.md`](docs/sources.md). Where the implementation knowingly differs from the spec, it says so there.

## License

MIT

FsNes.Core is an unofficial personal project and is not affiliated with Nintendo or any game rights holders. No commercial game ROMs are distributed.
