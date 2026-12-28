# NESAccuracyTests の 156 本と、CI の試験

TASVideos の [NESAccuracyTests](https://tasvideos.org/EmulatorResources/NESAccuracyTests) の 156 本を、CI のどの試験が見ているかの一覧。合格の数は `README.ja.md` の「正確さ」にある。

| 見ている所 | 本数 |
|---|---|
| この repo の CI（`core-rom-tests`） | 155 |
| 表示の側の repo の CI（`tv`） | 1 |

CI は、一覧の ROM が取れなければ赤になる。試験は、Core か試験を変える PR ごとと、`main` で毎日、全部の組を回す。

## CI で見ている 155 本

試験のファイルは `src/FsNes.Core.Tests/` からの場所。

| ROM のフォルダ | 本数 | ROM | 試験 |
|---|---|---|---|
| `cpu_exec_space` | 2 | `test_cpu_exec_space_apu`・`test_cpu_exec_space_ppuio` | `Integration/Cpu/CpuExecSpaceTests.fs` |
| `other` | 1 | `nestest` | `Golden/NestestTests.fs` |
| `apu_mixer` | 4 | `dmc`・`noise`・`square`・`triangle` | `Integration/Apu/ApuMixerTests.fs` |
| `apu_reset` | 6 | `4015_cleared`・`4017_timing`・`4017_written`・`irq_flag_cleared`・`len_ctrs_enabled`・`works_immediately` | `Integration/Apu/ApuResetTests.fs` |
| `apu_test` | 8 | `1-len_ctr`・`2-len_table`・`3-irq_flag`・`4-jitter`・`5-len_timing`・`6-irq_flag_timing`・`7-dmc_basics`・`8-dmc_rates` | `Integration/Apu/ApuTestRomTests.fs` |
| `blargg_apu_2005.07.30` | 11 | `01.len_ctr`・`02.len_table`・`03.irq_flag`・`04.clock_jitter`・`05.len_timing_mode0`・`06.len_timing_mode1`・`07.irq_flag_timing`・`08.irq_timing`・`09.reset_timing`・`10.len_halt_timing`・`11.len_reload_timing` | `Integration/Apu/BlarggApu2005Tests.fs` |
| `dmc_dma_during_read4` | 5 | `dma_2007_read`・`dma_2007_write`・`dma_4016_read`・`double_2007_read`・`read_write_2007` | `Integration/Apu/DmcDmaTests.fs` |
| `dmc_tests` | 4 | `buffer_retained`・`latency`・`status_irq`・`status` | `Integration/Apu/DmcWaveformTests.fs` |
| `dpcmletterbox` | 1 | `dpcmletterbox` | `Integration/Apu/DpcmLetterboxTests.fs` |
| `read_joy3` | 2 | `test_buttons`・`thorough_test` | `Integration/Apu/ReadJoy3Tests.fs` |
| `PaddleTest3` | 1 | `PaddleTest` | `Integration/Input/PaddleTest3Tests.fs` |
| `sprdma_and_dmc_dma` | 2 | `sprdma_and_dmc_dma_512`・`sprdma_and_dmc_dma` | `Integration/Apu/SprDmaDmcDmaTests.fs` |
| `volume_tests` | 1 | `volumes` | `Integration/Apu/VolumeTests.fs` |
| `blargg_nes_cpu_test5` | 2 | `cpu`・`official` | `Integration/Cpu/BlarggCpuTest5Tests.fs` |
| `branch_timing_tests` | 3 | `1.Branch_Basics`・`2.Backward_Branch`・`3.Forward_Branch` | `Integration/Cpu/BranchTimingTests.fs` |
| `cpu_dummy_reads` | 1 | `cpu_dummy_reads` | `Integration/Cpu/CpuDummyReadsTests.fs` |
| `cpu_dummy_writes` | 2 | `cpu_dummy_writes_oam`・`cpu_dummy_writes_ppumem` | `Integration/Cpu/CpuDummyWritesTests.fs` |
| `cpu_interrupts_v2` | 6 | `cpu_interrupts`・`1-cli_latency`・`2-nmi_and_brk`・`3-nmi_and_irq`・`4-irq_and_dma`・`5-branch_delays_irq` | `Integration/Cpu/CpuInterruptsTests.fs` |
| `cpu_reset` | 2 | `ram_after_reset`・`registers` | `Integration/Cpu/CpuResetTests.fs` |
| `cpu_timing_test6` | 1 | `cpu_timing_test` | `Integration/Cpu/CpuTimingTest6Tests.fs` |
| `instr_misc` | 1 | `instr_misc` | `Integration/Cpu/InstrMiscTests.fs` |
| `instr_test-v3` | 17 | `01-implied`・`02-immediate`・`03-zero_page`・`04-zp_xy`・`05-absolute`・`06-abs_xy`・`07-ind_x`・`08-ind_y`・`09-branches`・`10-stack`・`11-jmp_jsr`・`12-rts`・`13-rti`・`14-brk`・`15-special`・`all_instrs`・`official_only` | `Integration/Cpu/InstrTestV3Tests.fs` |
| `nes_instr_test` | 11 | `01-implied`・`02-immediate`・`03-zero_page`・`04-zp_xy`・`05-absolute`・`06-abs_xy`・`07-ind_x`・`08-ind_y`・`09-branches`・`10-stack`・`11-special` | `Integration/Cpu/InstrTestV3Tests.fs` |
| `instr_timing` | 1 | `instr_timing` | `Integration/Cpu/InstrTimingTests.fs` |
| `mmc3_irq_tests` | 6 | `1.Clocking`・`2.Details`・`3.A12_clocking`・`4.Scanline_timing`・`5.MMC3_rev_A`・`6.MMC3_rev_B` | `Integration/Mapper/Mmc3IrqTests.fs` |
| `mmc3_test` | 6 | `1-clocking`・`2-details`・`3-A12_clocking`・`4-scanline_timing`・`5-MMC3`・`6-MMC6` | `Integration/Mapper/Mmc3SmokeTests.fs` |
| `exram` | 1 | `mmc5exram` | `Integration/Mapper/Mmc5ExRamExecuteTests.fs` |
| `blargg_ppu_tests_2005.09.15b` | 5 | `palette_ram`・`power_up_palette`・`sprite_ram`・`vbl_clear_time`・`vram_access` | `Integration/Ppu/BlarggPpu2005Tests.fs` |
| `oam_read` | 1 | `oam_read` | `Integration/Ppu/BlarggPpuTests.fs` |
| `oam_stress` | 1 | `oam_stress` | `Integration/Ppu/BlarggPpuTests.fs` |
| `sprite_hit_tests_2005.10.05` | 11 | `01.basics`・`02.alignment`・`03.corners`・`04.flip`・`05.left_clip`・`06.right_edge`・`07.screen_bottom`・`08.double_height`・`09.timing_basics`・`10.timing_order`・`11.edge_timing` | `Integration/Ppu/BlarggPpuTests.fs` |
| `sprite_overflow_tests` | 5 | `1.Basics`・`2.Details`・`3.Timing`・`4.Obscure`・`5.Emulator` | `Integration/Ppu/BlarggPpuTests.fs` |
| `full_palette` | 2 | `flowing_palette`・`full_palette_smooth` | `Integration/Ppu/FullPaletteTests.fs` |
| `full_nes_palette` | 1 | `full_nes_palette` | `Integration/Ppu/FullPaletteTests.fs` |
| `scanline` | 1 | `scanline` | `Integration/Ppu/MidScanlineTests.fs` |
| `nmi_sync` | 1 | `demo_ntsc` | `Integration/Ppu/NmiSyncTests.fs` |
| `ppu_open_bus` | 1 | `ppu_open_bus` | `Integration/Ppu/PpuOpenBusTests.fs` |
| `ppu_vbl_nmi` | 10 | `01-vbl_basics`・`02-vbl_set_time`・`03-vbl_clear_time`・`04-nmi_control`・`05-nmi_timing`・`06-suppression`・`07-nmi_on_timing`・`08-nmi_off_timing`・`09-even_odd_frames`・`10-even_odd_timing` | `Integration/Ppu/PpuVblNmiTests.fs` |
| `scrolltest` | 1 | `scroll` | `Integration/Ppu/ScrollTests.fs` |
| `vbl_nmi_timing` | 7 | `1.frame_basics`・`2.vbl_timing`・`3.even_odd_frames`・`4.vbl_clear_timing`・`5.nmi_suppression`・`6.nmi_disable`・`7.nmi_timing` | `Integration/Ppu/VblNmiTimingTests.fs` |

`apu_mixer` の 4 本は、合否を耳で決める ROM。CI は、最後まで走ることと、打ち消しの残りの大きさを見る。`square`・`triangle`・`dmc` は、nesdev の式から計算した残りと 1 dB 以内であること。正しく混ぜても DMC の刻みの分は残るので、無音にはならない。`noise` の線は、残る 1 kHz の音が -30 dB を超える退行を見つけるもので、合格の線ではない。`noise` の合格は、ビープがふつうに聞こえる音量のスピーカーで聞いて決めた。作者の説明書きの基準は、雑音の中に目立つ音程が無いこと。

## 取り元や作者を書いておく 2 本

| ROM | 取り元と、見ているもの |
|---|---|
| `full_nes_palette` | 作者は blargg。christopherpow には無いので、作者の配布元 https://www.slack.net/~ant/nes-hacks/full_nes_palette.nes から取る。コミットが無いので sha256 だけで固定する。中身が変われば CI が赤になる。元の ROM は手元で作者の見本の写真と比べた。CI は、段ごとに強調と明るさ、列ごとに色相が変わる 448 通りの並びを見る。同じ手順の ROM を試験の中で組み立てた試験（`Unit/Ppu/PaletteRefillTests.fs`）も残している |
| `PaddleTest3` | 作者は Aaron Bottegal（3GenGames）。christopherpow/nes-test-roms のコミット `95d8f62` の URL と sha256 で固定する。CI は、つまみを端から端まで動かして、画面の値が 4D〜ED になるのを見る（画面が求める 62〜F2 の右の端には届かない）。パドルを読んで画面に出す ROM を組み立てた試験（`Unit/Input/PaddleScreenTests.fs`）も残している |

## この repo の CI で見ていない 1 本

| ROM | 理由と、代わりに見ているもの |
|---|---|
| `tvpassfail/tv` | 画素の縦横比と NTSC の色のにじみを見る ROM で、表示の側の話。NTSC 表示をオンにしたデスクトップ版で合格し、そのエミュレータの CI で見ている。この repo の CI は、同じ入力での Core の出力（色の番号と強調）を、合格している版のハッシュと比べる（`Integration/Ppu/TvPassFailTests.fs`） |

## 156 本のほかに、手元で見たもの

- rainwarrior の `31_test`（mapper 31。16 KB〜1 MB の 7 本）: 2026-12-19 に手元で 7 本とも合格した。nesdev の掲示板の添付なので CI では回していない（取得元: https://forums.nesdev.org/download/file.php?id=15195 ）
