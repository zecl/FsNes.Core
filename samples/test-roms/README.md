# 試験用の ROM

`.nes` は repo に入れていない（`.gitignore`）。CI と同じスクリプトで取る。もうあるファイルは取り直さない。

```bash
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full
```

どの ROM をどこから取るかは、スクリプトの一覧だけに書く。ほとんどは https://github.com/christopherpow/nes-test-roms にある。ライセンスは ROM ごとに違い、書かれていないものもある。

`nestest` だけなら `--suite nestest`。期待する記録の `nestest.log` も一緒に取る。

## ROM が無いとき

- 手元では、`RomFact` の試験は Skipped になり、ROM を直に読む試験は落ちる。
- CI では、一覧にある ROM の試験は Skipped にせず、落とす。
- 何が欠けているかは `TestRomPresenceTests` がまとめて出す。見るのはフォルダごとに 1 本以上あるかまでで、フォルダの中の欠けは見ない。

## 合否の見方

| 見方 | 例 |
|---|---|
| `$6000` の値（0 が合格） | `apu_test`・`mmc3_test`・`mmc3_test_2`・`ppu_vbl_nmi`・`cpu_interrupts_v2` |
| 画面の字 | `sprite_hit_tests`・`mmc3_irq_tests`・`blargg_apu_2005`・`dmc_dma` |
| 計算した画と比べる | `scanline`・`scrolltest`・`full_palette`・`exram`・`dpcmletterbox` |
| 音の大きさや波の形 | `volume_tests`・`dmc_tests` |
| 耳で決める（試験は、最後まで走ることと、打ち消しの残りの大きさを見る） | `apu_mixer` |

`apu_reset` と `cpu_reset` は、`$6000` に $81 が出たらリセットを押す。

フォルダの名前が入手元と違うもの:

| ここ | 入手元 |
|---|---|
| `nestest.nes` | `other/` |
| `apu_test/` | `apu_test/rom_singles/` |
| `blargg_apu_2005/` | `blargg_apu_2005.07.30/` |
| `blargg_ppu_tests_2005/` | `blargg_ppu_tests_2005.09.15b/` |
| `dmc_dma/` | `dmc_dma_during_read4/` |
| `instr_test_v5/` | `instr_test-v5/` |
| `mmc3_test_2/` | `mmc3_test_2/rom_singles/` |
| `sprite_hit_tests/` | `sprite_hit_tests_2005.10.05/` |

全体の結果は、repo の `README.ja.md` の「正確さ」にある。
