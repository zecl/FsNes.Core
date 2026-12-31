# FsNes.Core

![FsNes.Core: F# で書いた、爆速で正確な NES（ファミコン）エミュレータのコア](docs/images/banner.svg)

[English](README.md)

[![CI](https://github.com/zecl/FsNes.Core/actions/workflows/build-and-test.yml/badge.svg)](https://github.com/zecl/FsNes.Core/actions)
[![license MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE)
[![NuGet version](https://img.shields.io/nuget/v/FsNes.Core)](https://www.nuget.org/packages/FsNes.Core)
[![.NET 11](https://img.shields.io/badge/.NET-11-512bd4)](https://dotnet.microsoft.com/)

[![TASVideos 156/156](https://img.shields.io/badge/TASVideos-156%2F156-brightgreen)](#正確さ)
[![AccuracyCoin 147/147](https://img.shields.io/badge/AccuracyCoin-147%2F147-brightgreen)](#正確さ)
[![Holy Mapperel 40/40](https://img.shields.io/badge/Holy_Mapperel-40%2F40-brightgreen)](#正確さ)
[![mappers 67](https://img.shields.io/badge/mappers-67-blue)](#実装済みの機能)

<!-- TODO: 公開用のリポジトリと NuGet のパッケージができたら、CI と NuGet のバッジが出るかを確かめる -->

F# で書いた、爆速で正確な NES（ファミコン）エミュレータのコア。

[インストール](#インストール) · [クイックスタート](#クイックスタート) · [C# から使う](#c-から使う) · [RetroArch のコア](#retroarch-のコア)

![F# で書いた 1 つのコアが、.NET、C# のアプリ、ブラウザ、RetroArch、自作のツールで動く](docs/images/one-core.svg)

ブラウザで遊べるエミュレータ: **[zecl.dev](https://zecl.dev/works/fs-nes-emulator/play/)**

<a href="https://zecl.dev/works/fs-nes-emulator/play/"><img src="docs/images/browser-play.gif" width="380" alt="FsNes.Core がブラウザで動いている画面。1-1 でマリオがキノコを取り、曲に合わせて鍵盤が光る"></a>

## FsNes.Core を選ぶ理由

- **爆速**: 『スーパーマリオブラザーズ』の 1-1 を遊んでいる場面で、1 フレーム約 **45 µs**（.NET 11 の JIT、画面への描画なしのコアだけの時間）。1 秒に約 **2.2 万フレーム**、60fps の約 **370 倍**。測り方は [ベンチマーク](#ベンチマーク) を参照。
- **正確**: TASVideos の 156 本、AccuracyCoin の 147 項目、Holy Mapperel の 40 本は全部合格（[正確さ](#正確さ) を参照）。
- **自分のエミュレータがすぐ作れる**: 画面と音と入力をつなぐだけで、自分のファミコンエミュレータになる。最小限の例は [C# のサンプル](samples/FsNes.Sample.CSharp)。
- **ツールも作れる**: デバッガや、鳴っている音が光る鍵盤のようなツールも、コアの上に作れる（[こんなものも作れる](#こんなものも作れる) を参照）。
- **ファミコンの曲も鳴らせる**: ゲームの曲を取り出した NSF ファイル（`.nsf`）を `LoadNsf` で読み込んで、曲だけを再生できる。カートリッジに入っていた拡張音源（VRC6、VRC7、Namco 163、Sunsoft 5B）にも対応。
- **F# だけ**: ネイティブの依存なし。.NET 11（JIT / NativeAOT）で動き、Fable でブラウザでも動く。
- **C# からも使える**: C# 向けの API が同じパッケージに入っている（[C# から使う](#c-から使う) を参照）。
- **RetroArch でも動く**: 同じコアを .NET の NativeAOT でネイティブにビルドして、RetroArch のコアとしても使える（[RetroArch のコア](#retroarch-のコア) を参照）。
- **実際のエミュレータで使用中**: オンライン対戦と観戦ができる、実際に遊べるエミュレータのコアとして動いている。対戦と観戦の仕組みはコアの外にあるが、1 フレームの計算が速いので、ロールバック（相手の入力が遅れて届いたら、少し前に戻って計算し直す）もゲームを止めずにできる。 <!-- TODO: 公開したらリンク -->

![FsNes.Core の 2 つの仕組み。1: カートリッジの基板の種類を F# の型 1 つにまとめていて、書き忘れはコンパイラが教えてくれる。2: CPU が先に走り、PPU と APU は必要なときにまとめて追いつく](docs/images/how-it-works.ja.svg)

## ベンチマーク

コアだけのベンチ（CPU + PPU + APU、画面への描画なし）。1 フレームあたりの時間を、マイクロ秒（1,000 µs = 1 ms）で載せている。60fps のゲームが 1 フレームに使える時間は、約 16,700 µs。

| ROM | JIT（µs/フレーム） | NativeAOT（µs/フレーム） | JavaScript、Node（µs/フレーム） |
| --- | --- | --- | --- |
| 『スーパーマリオブラザーズ』の 1-1 を遊んでいる場面 | **45** | 57 | 1,430 |
| `nestest.nes` | 6.0 | 8.3 | 1,250 |
| `instr_test_v5/all_instrs.nes` | 42 | 50 | 1,210 |
| `mmc3_test/4-scanline_timing.nes` | 1.6 | 1.7 | 1,210 |
| `apu_mixer/dmc.nes` | 4.7 | 5.9 | 1,140 |

- **数字の取り方**: 3,000 フレームを 250 フレームごとに区切って測り、区間の中央値を取る。これを 10 回くり返し、その中央値を載せた。いちばん上の「約 45 µs」は、『スーパーマリオブラザーズ』の JIT の数字。
- **JIT と NativeAOT**: JIT は動かしながらよく通る所を最適化し直すので、この表ではどれも NativeAOT より速い。NativeAOT は RetroArch のコアに使っている。
- **計算を省いているところ**: .NET 版は、ゲームが待っているだけのループを早送りし、変わっていない行を描き直さない。テスト ROM の 4 本は画面がほとんど動かないので、実際のゲームよりずっと速い数字になる。JavaScript 版は、どちらもしない。
- **『スーパーマリオブラザーズ』**: 記録したボタン操作で遊んだ 320〜3,319 フレーム目。ROM と操作の記録は付属しないので、この行はこのリポジトリだけでは再現できない。
- **測った環境**: Ryzen 9 8945HS（8 コア 16 スレッド）、メモリ 32 GB、Windows 11 Pro、.NET SDK 11.0.101、Node.js 24.13.1。コミットは `e9e7eda`。

実行方法（デフォルトは上のテスト ROM 4 本。ROM は [ビルドとテスト](#ビルドとテスト) の取得スクリプトでダウンロードできる）:

```sh
# JIT
dotnet run --project src/FsNes.Core.Bench -c Release -- --cpu 2 --preheat 10

# NativeAOT
dotnet publish src/FsNes.Core.Bench -c Release -r linux-x64 -p:PublishAot=true -o out/bench
out/bench/fsnes-bench --cpu 2
```

オプション: `--warmup`（デフォルト 600 フレーム）、`--frames`（デフォルト 3000）、`--chunk`（デフォルト 250）、`--cpu`（1 つのコアに固定）、`--preheat`（デフォルト 2。測る前に余分に実行して、JIT の最適化を済ませる）、`--load`（セーブステートを読み込む時間も測る）。結果は TSV で、ROM ごとに 1 行出力する。上の表に使ったのは `medianChunkNs`（ナノ秒）。画面と音のハッシュも出るので、高速化で挙動が変わっていないかを確認できる。ブラウザ版（Fable）は別のランナー `node tools/fable-parity/build/BenchJs.js` で測る。詳しくは [`tools/bench/README.md`](tools/bench/README.md)。

コア、ベンチ、共通のビルド設定のどれかを変えるプルリクエストでは、変更前（A）と変更後（B）を A/B/B/A の順に測って比較する。どれかの ROM が 10 % を超えて遅くなるか、1 フレームの命令数が 1 % を超えて増えるか、1 フレームのメモリの確保が 8 バイトを超えて増えると、CI が落ちる。

## 正確さ

すべての結果を 1 本ずつ載せている。

| テスト | 合格 |
| --- | --- |
| TASVideos の [NESAccuracyTests](https://tasvideos.org/EmulatorResources/NESAccuracyTests) | **156 / 156** |
| [AccuracyCoin](https://github.com/100thCoin/AccuracyCoin)（ROM は `49387b0` のバージョン） | **147 / 147**（合否が出る全項目）|
| [Holy Mapperel](https://github.com/pinobatch/holy-mapperel) 0.02（マッパーのテスト） | **40 / 40** |
| [little-things-nes](https://github.com/pinobatch/little-things-nes) 20.10 のうち、正解がわかっているマッパーのテスト | **11 / 11** |

<details>
<summary>TASVideos の全 156 本</summary>

| フォルダ | ROM | 結果 | 確認場所 |
| --- | --- | --- | --- |
| `cpu_exec_space` | `test_cpu_exec_space_apu` | ✅ 合格 | CI |
| `cpu_exec_space` | `test_cpu_exec_space_ppuio` | ✅ 合格 | CI |
| `other` | `nestest` | ✅ 合格 | CI |
| `apu_mixer` | `dmc` | ✅ 合格 | CI |
| `apu_mixer` | `noise` | ✅ 合格 | CI |
| `apu_mixer` | `square` | ✅ 合格 | CI |
| `apu_mixer` | `triangle` | ✅ 合格 | CI |
| `apu_reset` | `4015_cleared` | ✅ 合格 | CI |
| `apu_reset` | `4017_timing` | ✅ 合格 | CI |
| `apu_reset` | `4017_written` | ✅ 合格 | CI |
| `apu_reset` | `irq_flag_cleared` | ✅ 合格 | CI |
| `apu_reset` | `len_ctrs_enabled` | ✅ 合格 | CI |
| `apu_reset` | `works_immediately` | ✅ 合格 | CI |
| `apu_test` | `1-len_ctr` | ✅ 合格 | CI |
| `apu_test` | `2-len_table` | ✅ 合格 | CI |
| `apu_test` | `3-irq_flag` | ✅ 合格 | CI |
| `apu_test` | `4-jitter` | ✅ 合格 | CI |
| `apu_test` | `5-len_timing` | ✅ 合格 | CI |
| `apu_test` | `6-irq_flag_timing` | ✅ 合格 | CI |
| `apu_test` | `7-dmc_basics` | ✅ 合格 | CI |
| `apu_test` | `8-dmc_rates` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `01.len_ctr` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `02.len_table` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `03.irq_flag` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `04.clock_jitter` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `05.len_timing_mode0` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `06.len_timing_mode1` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `07.irq_flag_timing` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `08.irq_timing` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `09.reset_timing` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `10.len_halt_timing` | ✅ 合格 | CI |
| `blargg_apu_2005.07.30` | `11.len_reload_timing` | ✅ 合格 | CI |
| `dmc_dma_during_read4` | `dma_2007_read` | ✅ 合格 | CI |
| `dmc_dma_during_read4` | `dma_2007_write` | ✅ 合格 | CI |
| `dmc_dma_during_read4` | `dma_4016_read` | ✅ 合格 | CI |
| `dmc_dma_during_read4` | `double_2007_read` | ✅ 合格 | CI |
| `dmc_dma_during_read4` | `read_write_2007` | ✅ 合格 | CI |
| `dmc_tests` | `buffer_retained` | ✅ 合格 | CI |
| `dmc_tests` | `latency` | ✅ 合格 | CI |
| `dmc_tests` | `status_irq` | ✅ 合格 | CI |
| `dmc_tests` | `status` | ✅ 合格 | CI |
| `dpcmletterbox` | `dpcmletterbox` | ✅ 合格 | CI |
| `read_joy3` | `test_buttons` | ✅ 合格 | CI |
| `read_joy3` | `thorough_test` | ✅ 合格 | CI |
| `sprdma_and_dmc_dma` | `sprdma_and_dmc_dma_512` | ✅ 合格 | CI |
| `sprdma_and_dmc_dma` | `sprdma_and_dmc_dma` | ✅ 合格 | CI |
| `volume_tests` | `volumes` | ✅ 合格 | CI |
| `blargg_nes_cpu_test5` | `cpu` | ✅ 合格 | CI |
| `blargg_nes_cpu_test5` | `official` | ✅ 合格 | CI |
| `branch_timing_tests` | `1.Branch_Basics` | ✅ 合格 | CI |
| `branch_timing_tests` | `2.Backward_Branch` | ✅ 合格 | CI |
| `branch_timing_tests` | `3.Forward_Branch` | ✅ 合格 | CI |
| `cpu_dummy_reads` | `cpu_dummy_reads` | ✅ 合格 | CI |
| `cpu_dummy_writes` | `cpu_dummy_writes_oam` | ✅ 合格 | CI |
| `cpu_dummy_writes` | `cpu_dummy_writes_ppumem` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `cpu_interrupts` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `1-cli_latency` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `2-nmi_and_brk` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `3-nmi_and_irq` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `4-irq_and_dma` | ✅ 合格 | CI |
| `cpu_interrupts_v2` | `5-branch_delays_irq` | ✅ 合格 | CI |
| `cpu_reset` | `ram_after_reset` | ✅ 合格 | CI |
| `cpu_reset` | `registers` | ✅ 合格 | CI |
| `cpu_timing_test6` | `cpu_timing_test` | ✅ 合格 | CI |
| `instr_misc` | `instr_misc` | ✅ 合格 | CI |
| `instr_test-v3` | `01-implied` | ✅ 合格 | CI |
| `instr_test-v3` | `02-immediate` | ✅ 合格 | CI |
| `instr_test-v3` | `03-zero_page` | ✅ 合格 | CI |
| `instr_test-v3` | `04-zp_xy` | ✅ 合格 | CI |
| `instr_test-v3` | `05-absolute` | ✅ 合格 | CI |
| `instr_test-v3` | `06-abs_xy` | ✅ 合格 | CI |
| `instr_test-v3` | `07-ind_x` | ✅ 合格 | CI |
| `instr_test-v3` | `08-ind_y` | ✅ 合格 | CI |
| `instr_test-v3` | `09-branches` | ✅ 合格 | CI |
| `instr_test-v3` | `10-stack` | ✅ 合格 | CI |
| `instr_test-v3` | `11-jmp_jsr` | ✅ 合格 | CI |
| `instr_test-v3` | `12-rts` | ✅ 合格 | CI |
| `instr_test-v3` | `13-rti` | ✅ 合格 | CI |
| `instr_test-v3` | `14-brk` | ✅ 合格 | CI |
| `instr_test-v3` | `15-special` | ✅ 合格 | CI |
| `instr_test-v3` | `all_instrs` | ✅ 合格 | CI |
| `instr_test-v3` | `official_only` | ✅ 合格 | CI |
| `nes_instr_test` | `01-implied` | ✅ 合格 | CI |
| `nes_instr_test` | `02-immediate` | ✅ 合格 | CI |
| `nes_instr_test` | `03-zero_page` | ✅ 合格 | CI |
| `nes_instr_test` | `04-zp_xy` | ✅ 合格 | CI |
| `nes_instr_test` | `05-absolute` | ✅ 合格 | CI |
| `nes_instr_test` | `06-abs_xy` | ✅ 合格 | CI |
| `nes_instr_test` | `07-ind_x` | ✅ 合格 | CI |
| `nes_instr_test` | `08-ind_y` | ✅ 合格 | CI |
| `nes_instr_test` | `09-branches` | ✅ 合格 | CI |
| `nes_instr_test` | `10-stack` | ✅ 合格 | CI |
| `nes_instr_test` | `11-special` | ✅ 合格 | CI |
| `instr_timing` | `instr_timing` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `1.Clocking` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `2.Details` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `3.A12_clocking` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `4.Scanline_timing` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `5.MMC3_rev_A` | ✅ 合格 | CI |
| `mmc3_irq_tests` | `6.MMC3_rev_B` | ✅ 合格 | CI |
| `mmc3_test` | `1-clocking` | ✅ 合格 | CI |
| `mmc3_test` | `2-details` | ✅ 合格 | CI |
| `mmc3_test` | `3-A12_clocking` | ✅ 合格 | CI |
| `mmc3_test` | `4-scanline_timing` | ✅ 合格 | CI |
| `mmc3_test` | `5-MMC3` | ✅ 合格 | CI |
| `mmc3_test` | `6-MMC6` | ✅ 合格 | CI |
| `exram` | `mmc5exram` | ✅ 合格 | CI |
| `blargg_ppu_tests_2005.09.15b` | `palette_ram` | ✅ 合格 | CI |
| `blargg_ppu_tests_2005.09.15b` | `power_up_palette` | ✅ 合格 | CI |
| `blargg_ppu_tests_2005.09.15b` | `sprite_ram` | ✅ 合格 | CI |
| `blargg_ppu_tests_2005.09.15b` | `vbl_clear_time` | ✅ 合格 | CI |
| `blargg_ppu_tests_2005.09.15b` | `vram_access` | ✅ 合格 | CI |
| `oam_read` | `oam_read` | ✅ 合格 | CI |
| `oam_stress` | `oam_stress` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `01.basics` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `02.alignment` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `03.corners` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `04.flip` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `05.left_clip` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `06.right_edge` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `07.screen_bottom` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `08.double_height` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `09.timing_basics` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `10.timing_order` | ✅ 合格 | CI |
| `sprite_hit_tests_2005.10.05` | `11.edge_timing` | ✅ 合格 | CI |
| `sprite_overflow_tests` | `1.Basics` | ✅ 合格 | CI |
| `sprite_overflow_tests` | `2.Details` | ✅ 合格 | CI |
| `sprite_overflow_tests` | `3.Timing` | ✅ 合格 | CI |
| `sprite_overflow_tests` | `4.Obscure` | ✅ 合格 | CI |
| `sprite_overflow_tests` | `5.Emulator` | ✅ 合格 | CI |
| `full_palette` | `flowing_palette` | ✅ 合格 | CI |
| `full_palette` | `full_palette_smooth` | ✅ 合格 | CI |
| `scanline` | `scanline` | ✅ 合格 | CI |
| `nmi_sync` | `demo_ntsc` | ✅ 合格 | CI |
| `ppu_open_bus` | `ppu_open_bus` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `01-vbl_basics` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `02-vbl_set_time` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `03-vbl_clear_time` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `04-nmi_control` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `05-nmi_timing` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `06-suppression` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `07-nmi_on_timing` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `08-nmi_off_timing` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `09-even_odd_frames` | ✅ 合格 | CI |
| `ppu_vbl_nmi` | `10-even_odd_timing` | ✅ 合格 | CI |
| `scrolltest` | `scroll` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `1.frame_basics` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `2.vbl_timing` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `3.even_odd_frames` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `4.vbl_clear_timing` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `5.nmi_suppression` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `6.nmi_disable` | ✅ 合格 | CI |
| `vbl_nmi_timing` | `7.nmi_timing` | ✅ 合格 | CI |
| `full_nes_palette` | `full_nes_palette` | ✅ 合格 | CI |
| `PaddleTest3` | `PaddleTest3` | ✅ 合格 | CI |
| `tvpassfail` | `tv` | ✅ 合格 | デスクトップ版のエミュレータの CI（NTSC 表示オン） |

</details>

<details>
<summary>AccuracyCoin の全 147 項目</summary>

テストでは、ROM のメニューで Start を押して全項目を実行し、項目ごとの結果をメモリから読み取る。合否が出る 147 項目はすべて合格。Power On State の 5 項目は値を表示するだけで、合否はない。

| ページ | 項目 | 結果 |
| --- | --- | --- |
| CPU Behavior | `ROM is not writable` | ✅ 合格 |
| CPU Behavior | `RAM Mirroring` | ✅ 合格 |
| CPU Behavior | `PC Wraparound` | ✅ 合格 |
| CPU Behavior | `The Decimal Flag` | ✅ 合格 |
| CPU Behavior | `The B Flag` | ✅ 合格 |
| CPU Behavior | `Dummy read cycles` | ✅ 合格 |
| CPU Behavior | `Dummy write cycles` | ✅ 合格 |
| CPU Behavior | `Open Bus` | ✅ 合格 |
| CPU Behavior | `All NOP instructions` | ✅ 合格 |
| Addressing mode wraparound | `Absolute Indexed` | ✅ 合格 |
| Addressing mode wraparound | `Zero Page Indexed` | ✅ 合格 |
| Addressing mode wraparound | `Indirect` | ✅ 合格 |
| Addressing mode wraparound | `Indirect, X` | ✅ 合格 |
| Addressing mode wraparound | `Indirect, Y` | ✅ 合格 |
| Addressing mode wraparound | `Relative` | ✅ 合格 |
| Unofficial Instructions: SLO | `$03 SLO Indirect,X` | ✅ 合格 |
| Unofficial Instructions: SLO | `$07 SLO Zero Page` | ✅ 合格 |
| Unofficial Instructions: SLO | `$0F SLO Absolute` | ✅ 合格 |
| Unofficial Instructions: SLO | `$13 SLO Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: SLO | `$17 SLO Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: SLO | `$1B SLO Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: SLO | `$1F SLO Absolute,X` | ✅ 合格 |
| Unofficial Instructions: RLA | `$23 RLA Indirect,X` | ✅ 合格 |
| Unofficial Instructions: RLA | `$27 RLA Zero Page` | ✅ 合格 |
| Unofficial Instructions: RLA | `$2F RLA Absolute` | ✅ 合格 |
| Unofficial Instructions: RLA | `$33 RLA Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: RLA | `$37 RLA Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: RLA | `$3B RLA Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: RLA | `$3F RLA Absolute,X` | ✅ 合格 |
| Unofficial Instructions: SRE | `$43 SRE Indirect,X` | ✅ 合格 |
| Unofficial Instructions: SRE | `$47 SRE Zero Page` | ✅ 合格 |
| Unofficial Instructions: SRE | `$4F SRE Absolute` | ✅ 合格 |
| Unofficial Instructions: SRE | `$53 SRE Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: SRE | `$57 SRE Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: SRE | `$5B SRE Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: SRE | `$5F SRE Absolute,X` | ✅ 合格 |
| Unofficial Instructions: RRA | `$63 RRA Indirect,X` | ✅ 合格 |
| Unofficial Instructions: RRA | `$67 RRA Zero Page` | ✅ 合格 |
| Unofficial Instructions: RRA | `$6F RRA Absolute` | ✅ 合格 |
| Unofficial Instructions: RRA | `$73 RRA Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: RRA | `$77 RRA Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: RRA | `$7B RRA Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: RRA | `$7F RRA Absolute,X` | ✅ 合格 |
| Unofficial Instructions: *AX | `$83 SAX Indirect,X` | ✅ 合格 |
| Unofficial Instructions: *AX | `$87 SAX Zero Page` | ✅ 合格 |
| Unofficial Instructions: *AX | `$8F SAX Absolute` | ✅ 合格 |
| Unofficial Instructions: *AX | `$97 SAX Zero Page,Y` | ✅ 合格 |
| Unofficial Instructions: *AX | `$A3 LAX Indirect,X` | ✅ 合格 |
| Unofficial Instructions: *AX | `$A7 LAX Zero Page` | ✅ 合格 |
| Unofficial Instructions: *AX | `$AF LAX Absolute` | ✅ 合格 |
| Unofficial Instructions: *AX | `$B3 LAX Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: *AX | `$B7 LAX Zero Page,Y` | ✅ 合格 |
| Unofficial Instructions: *AX | `$BF LAX Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: DCP | `$C3 DCP Indirect,X` | ✅ 合格 |
| Unofficial Instructions: DCP | `$C7 DCP Zero Page` | ✅ 合格 |
| Unofficial Instructions: DCP | `$CF DCP Absolute` | ✅ 合格 |
| Unofficial Instructions: DCP | `$D3 DCP Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: DCP | `$D7 DCP Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: DCP | `$DB DCP Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: DCP | `$DF DCP Absolute,X` | ✅ 合格 |
| Unofficial Instructions: ISC | `$E3 ISC Indirect,X` | ✅ 合格 |
| Unofficial Instructions: ISC | `$E7 ISC Zero Page` | ✅ 合格 |
| Unofficial Instructions: ISC | `$EF ISC Absolute` | ✅ 合格 |
| Unofficial Instructions: ISC | `$F3 ISC Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: ISC | `$F7 ISC Zero Page,X` | ✅ 合格 |
| Unofficial Instructions: ISC | `$FB ISC Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: ISC | `$FF ISC Absolute,X` | ✅ 合格 |
| Unofficial Instructions: SH* | `$93 SHA Indirect,Y` | ✅ 合格 |
| Unofficial Instructions: SH* | `$9F SHA Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: SH* | `$9B SHS Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: SH* | `$9C SHY Absolute,X` | ✅ 合格 |
| Unofficial Instructions: SH* | `$9E SHX Absolute,Y` | ✅ 合格 |
| Unofficial Instructions: SH* | `$BB LAE Absolute,Y` | ✅ 合格 |
| Unofficial Immediates | `$0B ANC Immediate` | ✅ 合格 |
| Unofficial Immediates | `$2B ANC Immediate` | ✅ 合格 |
| Unofficial Immediates | `$4B ASR Immediate` | ✅ 合格 |
| Unofficial Immediates | `$6B ARR Immediate` | ✅ 合格 |
| Unofficial Immediates | `$8B ANE Immediate` | ✅ 合格 |
| Unofficial Immediates | `$AB LXA Immediate` | ✅ 合格 |
| Unofficial Immediates | `$CB AXS Immediate` | ✅ 合格 |
| Unofficial Immediates | `$EB SBC Immediate` | ✅ 合格 |
| CPU Interrupts | `Interrupt flag latency` | ✅ 合格 |
| CPU Interrupts | `NMI Overlap BRK` | ✅ 合格 |
| CPU Interrupts | `NMI Overlap IRQ` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + Open Bus` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + $2002 Read` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + $2007 Read` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + $2007 Write` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + $4015 Read` | ✅ 合格 |
| APU Registers and DMA tests | `DMA + $4016 Read` | ✅ 合格 |
| APU Registers and DMA tests | `DMC DMA Bus Conflicts` | ✅ 合格 |
| APU Registers and DMA tests | `DMC DMA + OAM DMA` | ✅ 合格 |
| APU Registers and DMA tests | `Explicit DMA Abort` | ✅ 合格 |
| APU Registers and DMA tests | `Implicit DMA Abort` | ✅ 合格 |
| APU Tests | `Length Counter` | ✅ 合格 |
| APU Tests | `Length Table` | ✅ 合格 |
| APU Tests | `Frame Counter IRQ` | ✅ 合格 |
| APU Tests | `Frame Counter 4-step` | ✅ 合格 |
| APU Tests | `Frame Counter 5-step` | ✅ 合格 |
| APU Tests | `Delta Modulation Channel` | ✅ 合格 |
| APU Tests | `APU Register Activation` | ✅ 合格 |
| APU Tests | `Controller Strobing` | ✅ 合格 |
| APU Tests | `Controller Clocking` | ✅ 合格 |
| CPU Behavior 2 | `Instruction Timing` | ✅ 合格 |
| CPU Behavior 2 | `Implied Dummy Reads` | ✅ 合格 |
| CPU Behavior 2 | `Branch Dummy Reads` | ✅ 合格 |
| CPU Behavior 2 | `JSR Edge Cases` | ✅ 合格 |
| CPU Behavior 2 | `Internal Data Bus` | ✅ 合格 |
| CPU Behavior 2 | `DMA Landing on Write` | ✅ 合格 |
| CPU Behavior 2 | `DMC Reload Timing` | ✅ 合格 |
| CPU Behavior 2 | `DMC Playback Rate` | ✅ 合格 |
| Power On State | `PPU Reset Flag` | —（値を表示するだけで、合否なし） |
| Power On State | `CPU RAM` | —（値を表示するだけで、合否なし） |
| Power On State | `CPU Registers` | —（値を表示するだけで、合否なし） |
| Power On State | `PPU RAM` | —（値を表示するだけで、合否なし） |
| Power On State | `Palette RAM` | —（値を表示するだけで、合否なし） |
| PPU Behavior | `CHR ROM is not writable` | ✅ 合格 |
| PPU Behavior | `PPU Register Mirroring` | ✅ 合格 |
| PPU Behavior | `PPU Register Open Bus` | ✅ 合格 |
| PPU Behavior | `PPU Read Buffer` | ✅ 合格 |
| PPU Behavior | `Palette RAM Quirks` | ✅ 合格 |
| PPU VBlank Timing | `VBlank beginning` | ✅ 合格 |
| PPU VBlank Timing | `VBlank end` | ✅ 合格 |
| PPU VBlank Timing | `NMI Control` | ✅ 合格 |
| PPU VBlank Timing | `NMI Timing` | ✅ 合格 |
| PPU VBlank Timing | `NMI Suppression` | ✅ 合格 |
| PPU VBlank Timing | `NMI at VBlank end` | ✅ 合格 |
| PPU VBlank Timing | `NMI disabled at VBlank` | ✅ 合格 |
| Sprite Evaluation | `Sprite overflow behavior` | ✅ 合格 |
| Sprite Evaluation | `Sprite 0 Hit behavior` | ✅ 合格 |
| Sprite Evaluation | `$2002 flag timing` | ✅ 合格 |
| Sprite Evaluation | `Suddenly Resize Sprite` | ✅ 合格 |
| Sprite Evaluation | `Misaligned OAM DMA` | ✅ 合格 |
| Sprite Evaluation | `Arbitrary Sprite zero` | ✅ 合格 |
| Sprite Evaluation | `Misaligned OAM behavior` | ✅ 合格 |
| Sprite Evaluation | `OAM Corruption` | ✅ 合格 |
| PPU Misc. | `t Register Quirks` | ✅ 合格 |
| PPU Misc. | `Address $2004 behavior` | ✅ 合格 |
| PPU Misc. | `INC $4014` | ✅ 合格 |
| PPU Misc. | `Rendering Flag Behavior` | ✅ 合格 |
| PPU Misc. | `$2007 read w/ rendering` | ✅ 合格 |
| PPU Misc. | `$2004 Stress Test` | ✅ 合格 |
| PPU Misc. | `$2007 Stress Test` | ✅ 合格 |
| Advanced Background Evaluation | `Attributes As Tiles` | ✅ 合格 |
| Advanced Background Evaluation | `Stale BG Shift Registers` | ✅ 合格 |
| Advanced Background Evaluation | `BG Serial In` | ✅ 合格 |
| Advanced Background Evaluation | `ALE + Read` | ✅ 合格 |
| Advanced Background Evaluation | `Hybrid Addresses` | ✅ 合格 |
| Advanced Sprite Evaluation | `Sprites On Scanline 0` | ✅ 合格 |
| Advanced Sprite Evaluation | `Stale Sprite Shift Regs` | ✅ 合格 |
| Advanced Sprite Evaluation | `Frozen OAM2 Increment` | ✅ 合格 |
| Advanced Sprite Evaluation | `Misaligned OAM2 Address` | ✅ 合格 |

</details>

<details>
<summary>Holy Mapperel の全 40 本</summary>

| ROM | マッパー | 結果 |
| --- | --- | --- |
| `M0_P32K_C8K_V` | 0 | ✅ 合格 |
| `M0_P32K_CR32K_V` | 0 | ✅ 合格 |
| `M0_P32K_CR8K_V` | 0 | ✅ 合格 |
| `M1_P128K` | 1 | ✅ 合格 |
| `M1_P128K_C128K` | 1 | ✅ 合格 |
| `M1_P128K_C128K_S8K` | 1 | ✅ 合格 |
| `M1_P128K_C128K_W8K` | 1 | ✅ 合格 |
| `M1_P128K_C32K` | 1 | ✅ 合格 |
| `M1_P128K_C32K_S8K` | 1 | ✅ 合格 |
| `M1_P128K_C32K_W8K` | 1 | ✅ 合格 |
| `M1_P128K_CR8K` | 1 | ✅ 合格 |
| `M1_P512K_CR8K_S32K` | 1 | ✅ 合格 |
| `M1_P512K_CR8K_S8K` | 1 | ✅ 合格 |
| `M1_P512K_S32K` | 1 | ✅ 合格 |
| `M1_P512K_S8K` | 1 | ✅ 合格 |
| `M2_P128K_CR8K_V` | 2 | ✅ 合格 |
| `M2_P128K_V` | 2 | ✅ 合格 |
| `M3_P32K_C32K_H` | 3 | ✅ 合格 |
| `M4_P128K` | 4 | ✅ 合格 |
| `M4_P128K_CR32K` | 4 | ✅ 合格 |
| `M4_P128K_CR8K` | 4 | ✅ 合格 |
| `M4_P256K_C256K` | 4 | ✅ 合格 |
| `M7_P128K` | 7 | ✅ 合格 |
| `M7_P128K_CR8K` | 7 | ✅ 合格 |
| `M9_P128K_C64K` | 9 | ✅ 合格 |
| `M10_P128K_C64K_S8K` | 10 | ✅ 合格 |
| `M10_P128K_C64K_W8K` | 10 | ✅ 合格 |
| `M11_P64K_C64K_V` | 11 | ✅ 合格 |
| `M11_P64K_CR32K_V` | 11 | ✅ 合格 |
| `M28_P512K` | 28 | ✅ 合格 |
| `M28_P512K_CR32K` | 28 | ✅ 合格 |
| `M34_P128K_CR8K_H` | 34 | ✅ 合格 |
| `M34_P128K_H` | 34 | ✅ 合格 |
| `M66_P64K_C16K_V` | 66 | ✅ 合格 |
| `M69_P128K_C64K_S8K` | 69 | ✅ 合格 |
| `M69_P128K_C64K_W8K` | 69 | ✅ 合格 |
| `M78.3_P128K_C64K` | 78.3 | ✅ 合格 |
| `M118_P128K_C64K` | 118 | ✅ 合格 |
| `M180_P128K_CR8K_H` | 180 | ✅ 合格 |
| `M180_P128K_H` | 180 | ✅ 合格 |

</details>

合格の基準: ROM が合否を出すものは、その判定に従う。CRC を表示するだけのものは、ROM のソースに書かれた値と比較する。画面や音で判断するものは、ROM のデータやソースから計算した正解と比較する。`full_nes_palette` は作者の見本写真と目視で比較し、CI では 448 色の並びをチェックする。`PaddleTest3` は、画面に出る指定の 62〜F2 に対して、実際の値は 4D〜ED になる。`apu_mixer` の `square`・`triangle`・`dmc` は、ビープ音の間がほぼ無音になることを求める。間にごく小さい音が残るが、ビープ音より 40〜43 dB 小さく、nesdev の式から計算した値との差も 1 dB 以内なので、合格としている。実機の音とは比較していない。どのテストがどの ROM を使うかは [`docs/nes-accuracy-tests.md`](docs/nes-accuracy-tests.md) にある。

既知の未実装: Jaleco JF-13（mapper 86）の ADPCM の音声。

## インストール

```sh
dotnet add package FsNes.Core
```

<!-- TODO: 公開後に NuGet へのリンク -->

対応フレームワークは `net11.0` で、依存は FSharp.Core と Thoth.Json だけ。`fable/` に F# のソースも入っているので、Fable で JavaScript にできる。

## クイックスタート

ゲームの ROM は付属しない。自分で用意したものを使う。

```fsharp
open FsNes.Core
open FsNes.Core.Emulator

match NesEmulator.LoadRom "game.nes" with   // または NesEmulator.LoadRomBytes bytes
| Ok emu ->
    let e = emu :> IEmulator
    e.SetInput(0, 0b0000_1000uy)   // 1P がスタートを押している
    e.RunFrame()
    let pixels: uint32[] = e.FrameBuffer      // 256 x 240
    let samples: int16[] = e.DrainAudio()     // モノラル、44100 Hz
    ()
| Error err -> printfn "%A" err               // 例: UnsupportedMapper 30
```

- **入力**: `SetInput(player, buttons)` の player は `0`（1P）か `1`（2P）。1 ボタン 1 ビットで、ビット 0 が A、1 が B、2 が Select、3 が Start、4 が上、5 が下、6 が左、7 が右（`Input.NesButton.bit`）。次に設定するまでその値が続く。
- **画面**: `FrameBuffer` は 256 × 240 の `uint32` で、左上から 1 行ずつ並ぶ。読み取り専用として扱う（前のフレームと同じ行は描き直さないので、外から書き込んだピクセルが残ることがある）。デフォルトのパレットでは 1 ピクセルが `0xAARRGGBB`。赤を下位バイトに置きたいとき（canvas に RGBA のバイト列で渡すときなど）は、`ISystemPalette.SystemPalette` を `Array.map Ppu.Palette.toAbgr Ppu.Palette.nesColors` に、`ISystemPaletteOrder.RedInLowByte` を `true` にする。こうすると、色の強調（emphasis）で暗くする色を取り違えない。
- **音**: `DrainAudio()` は前回呼んでから今までの音を返す。バッファは 8192 サンプル（約 11 フレーム分）で、あふれると古い音から消えるので、毎フレーム呼ぶ。モノラルの `int16` で、サンプリング周波数は `AudioSampleRate`（常に 44100）。
- **読み込み**: `LoadRom path`（.NET だけ）、`LoadRomBytes bytes`、`LoadNsf bytes` は `Result` を返す。失敗は `Cartridge.INes.INesError`（`FileTooSmall`、`InvalidMagic`、`UnsupportedMapper`、`UnsupportedFormat`、`EmptyPrgRom`、`ChrRomRequired`）と `Cartridge.NsfError`（`NsfTooShort`、`NsfBadMagic`、`NsfNoSongs`、`NsfLoadBelow8000`）。`LoadRom` は、ファイルが無いときは `Error` でなく `FileNotFoundException` になる。

セーブステート、バッテリセーブ、ソフトリセット、周辺機器は、同じオブジェクトの別のインターフェイスで使う: `ISaveState`、`IBatterySave`、`ISoftReset`、`IExpansionInput`（[`src/FsNes.Core/Emulator/IEmulator.fs`](src/FsNes.Core/Emulator/IEmulator.fs)）。ほかの API や詳細は [`docs/usage.ja.md`](docs/usage.ja.md) にある。

## C# から使う

C# 向けの API が同じパッケージに入っている。F# の `Result` や `Option` を意識せずに使える。

```csharp
using FsNes.CSharp;

if (!Nes.TryLoad(File.ReadAllBytes("game.nes"), out var nes, out var error))
{
    Console.WriteLine(error);
    return;
}

// ゲーム内のセーブ（バッテリセーブ）。最初の RunFrame より前に読み込む
if (File.Exists("game.sav"))
    nes.LoadBattery(File.ReadAllBytes("game.sav"));

nes.SetInput(0, Buttons.Start);
nes.RunFrame();
var pixels = nes.Frame;           // 256 x 240
var samples = nes.DrainAudio();   // モノラル、44100 Hz
```

セーブステート、バッテリセーブ、光線銃（Zapper）:

```csharp
// セーブステート
File.WriteAllBytes("game.state", nes.SaveState());
if (!nes.TryLoadState(File.ReadAllBytes("game.state")))
    Console.WriteLine("このセーブは読めません。");

// ゲーム内のセーブ（バッテリセーブ）。終了時に書き出す
if (nes.TryGetBattery(out var battery))
    File.WriteAllBytes("game.sav", battery);

// 光線銃で画面の (128, 120) を撃つ
nes.ZapperAttached = true;
nes.SetZapper(128, 120, trigger: true);
nes.RunFrame();   // このフレームで、撃ったことがゲームに伝わる
```

- `Frame` の 1 ピクセルは `uint` の `0xAARRGGBB`。次の `RunFrame` で書き換わるので、残しておきたいときは `ToArray()` でコピーする。
- 光線銃の引き金は、`trigger: false` を渡すまで引いたまま。
- `LoadState` は壊れたセーブで例外を投げる。`TryLoadState` は `false` を返し、今の状態は変わらない。
- ボタンは `Buttons.A | Buttons.Start` のように組み合わせる。
- 画面と音が出て遊べるサンプルが [`samples/FsNes.Sample.CSharp`](samples/FsNes.Sample.CSharp) にある（Silk.NET）:

```sh
dotnet run --project samples/FsNes.Sample.CSharp -c Release -- path/to/game.nes
```

## JavaScript で使う（Fable）

画面や音を出す側も F# で書いて FsNes.Core を参照し、まとめて Fable で JavaScript に変換する。そのために、NuGet パッケージの `fable/` に F# のソースを入れてある。

FsNes.Core がブラウザで動くのは、[Fable](https://fable.io/) のおかげです。開発しているみなさんに感謝します。

```sh
dotnet new tool-manifest
dotnet tool install fable --version 5.28.0
dotnet fable src/YourApp -o build --noCache
```

- 読み込みは `LoadRomBytes` を使う。`LoadRom` はファイルのパスを受け取るので、Fable では使えない。
- 自分のプロジェクトに `<Nullable>disable</Nullable>` を入れる。Fable でのセーブステートは Thoth.Json を使っていて、nullness のチェックと両立しない。
- `--noCache` は外さない。外すと Fable のキャッシュが原因でビルドが止まったことがある。

このリポジトリで試す場合:

```sh
dotnet tool restore
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest
dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache
node tools/fable-parity/build/TraceFrames.js samples/test-roms/nestest.nes 60 frames.txt
```

## こんなものも作れる

遊ぶためのエミュレータだけでなく、コアの内部状態を使ったツールも作れる。`NesEmulator.Machine` から、CPU、PPU、APU、メモリの今の状態を読める。次の例は、どれもこのコアを使って実際に作り、動かしているもの（コードはこのリポジトリには入っていない）。

- **デバッガ**: CPU のレジスタと逆アセンブル、メモリの表示と書き換え、ウォッチポイント
- **描画の中身を見る**: ネームテーブル、パターンテーブル、パレット、スプライト、スクロールの位置
- **音を見る**: 鳴っている音が光る鍵盤、ピアノロール、チャンネルごとの波形
- **遊び方を広げる**: 巻き戻し、入力の記録と再生、RAM の値を絞り込んで探すツール

## 構成

| 場所 | 内容 |
| --- | --- |
| `src/FsNes.Core` | エミュレータのコア。NuGet で配布するのはこれだけ |
| `src/FsNes.Core.Tests` | テスト。テスト ROM を使うものは `Category=Rom` |
| `src/FsNes.Core.Bench` | ベンチ（JIT と NativeAOT） |
| `src/FsNes.Libretro.FSharp` | RetroArch 用の libretro コア（NativeAOT） |
| `src/FsNes.Libretro.FSharp.Tests` | libretro コアのテスト |
| `src/FsNes.Core.CSharp.Tests` | ビルドしたパッケージを C# から使えるか確認するテスト |
| `samples/FsNes.Sample.CSharp` | C# のサンプル（画面・音・キーボード） |
| `tools/bench` | A/B のベンチと命令数を比較するスクリプト、Fable（JS）版のベンチ |
| `tools/fable-parity` | .NET 版と Fable（JS）版の動作が一致するかを確認する |
| `tools/frame-diff` | 2 つのバージョンの画面と音をフレームごとに比較する |
| `docs/sources.md` | 値や挙動の根拠にした資料のページ |
| `docs/build.md` | ビルドのルール（参照とファイルの並び順の理由） |

`src/FsNes.Core` の中:

| フォルダ | 内容 |
| --- | --- |
| `Cpu` | 6502（2A03）: 公式命令と非公式命令、割り込み、逆アセンブラ |
| `Ppu` | 2C02: 背景とスプライトの描画、スクロール、VBlank と NMI、パレット |
| `Apu` | 矩形波 2 つ、三角波、ノイズ、DMC、フレームカウンタ、ミキサー |
| `Bus` | CPU のメモリマップ、DMA、CPU と PPU の同期、チート |
| `Cartridge` | iNES と NES 2.0 のヘッダ、NSF、IPS / BPS のパッチ、ヘッダの補正 |
| `Mapper` | マッパーと、その IRQ カウンタ・拡張音源 |
| `Input` | 標準コントローラと周辺機器 |
| `Emulator` | 全体をまとめる `NesMachine`、外部から使う `NesEmulator`、セーブステート、NSF の再生 |

## 実装済みの機能

- **CPU**: 公式命令と非公式命令（不安定な一部を除く）、命令ごとのサイクル数とダミーリード、IRQ と NMI
- **PPU**: ドット単位の描画、奇数フレームの 1 ドットスキップ、スプライト 0 ヒット、MMC3 に渡す A12 のタイミング
- **APU**: 5 チャンネルすべて
- **拡張音源**: VRC6、VRC7、Namco 163、Sunsoft 5B、MMC5
- **マッパー**: 67 種と NSF: 0, 1, 2, 3, 4, 5, 7, 9, 10, 11, 13, 16, 18, 19, 21, 22, 23, 24, 25, 26, 28, 31, 32, 33, 34, 48, 65, 66, 67, 68, 69, 70, 71, 72, 73, 75, 76, 77, 78, 80, 82, 85, 86, 87, 88, 89, 92, 93, 94, 95, 96, 97, 118, 140, 152, 153, 154, 155, 159, 180, 184, 185, 206, 207, 210, 228, 232
- **ROM の形式**: iNES と NES 2.0 のヘッダ（サブマッパーを含む）、NSF、IPS / BPS のパッチ
- **周辺機器**: 標準コントローラ、Zapper、アルカノイドのパドル、ハイパーショット、おえかきタブレット、ファミリーベーシックのキーボード、ファミコンの 2P のマイク
- **そのほか**: セーブステート、バッテリセーブ（Bandai のシリアル EEPROM を含む）、ゲームジーニーのコード

## RetroArch のコア

`src/FsNes.Libretro.FSharp` を NativeAOT で publish すると、RetroArch で使えるコアができる。

<p>
  <img src="docs/images/retroarch-game.png" width="38%" alt="RetroArch の上で、FsNes.Core のコアがゲームを動かしている画面">
  <img src="docs/images/retroarch-core-info.png" width="48%" alt="RetroArch のコア情報の画面。コアバージョン 1.0.0、ライセンス MIT">
</p>

Linux（x64）:

```sh
sudo apt-get install -y clang zlib1g-dev
dotnet restore src/FsNes.Libretro.FSharp -r linux-x64 -p:PublishAot=true
dotnet publish src/FsNes.Libretro.FSharp -r linux-x64 -c Release -p:PublishAot=true --no-restore
```

`restore` にも `-p:PublishAot=true` が必要。付けないと `.so` が生成されない。

Windows（x64）は、Visual Studio の「C++ によるデスクトップ開発」をインストールしてから:

```sh
dotnet publish src/FsNes.Libretro.FSharp -r win-x64 -c Release -p:PublishAot=true
```

ビルドしたら、次の 2 つをコピーする:

- `bin/Release/net11.0/<rid>/publish/fsnes_core_libretro.so`（Windows は `.dll`）を RetroArch の `cores/` へ
- `src/FsNes.Libretro.FSharp/fsnes_core_libretro.info` を RetroArch の `info/` へ（`cores/` に置くとコアの名前が Unknown になる）

## ビルドとテスト

.NET 11 の SDK が必要。

```sh
dotnet build src/FsNes.Core
dotnet test src/FsNes.Core.Tests --filter "Category!=Rom"
```

テスト ROM はリポジトリに含まれていない。先にダウンロードしてから、ROM のテストを実行する:

```sh
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full
dotnet build src/FsNes.Core.Tests -c Release
dotnet fsi .github/scripts/ci/run-rom-tests.fsx all
```

## 出典

実装のメモと、その元になった仕様（主に [NESdev Wiki](https://www.nesdev.org/wiki/)）は [`docs/sources.md`](docs/sources.md) にある。仕様とあえて違う実装にしているところも、そこに書いてある。

## ライセンス

MIT

FsNes.Core は個人による非公式のプロジェクトで、任天堂および各ゲームの権利者とは関係ありません。市販ゲームの ROM は配布していません。
