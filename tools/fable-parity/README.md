# fable-parity — native ↔ Fable-JS の挙動突合 harness

FsNes.Core は Fable で JS にも transpile される。
Fable-JS は **8/16bit 整数の同型内算術をマスクしない**（[公式 docs](https://fable.io/docs/javascript/compatibility.html)）ため、
byte/uint16 の wrap に依存する箇所は `&&& 0xFFuy` / `&&& 0xFFFFus` の明示マスクが必要
（.NET では冗長＝no-op・JIT が elide する）。

この harness は「wrap サイトを眼で探さない」ための収束ツール。ROM を両ランタイムで
ステップ実行して CPU トレースを突合し、**最初にずれた命令**を教えてくれる。

ここは FsNes.Core だけを読む。

## 使い方（ローカル・ワンコマンド推奨）

```bash
dotnet fsi tools/fable-parity/run-parity.fsx
```

CI の `fable-parity` job を忠実に写したランナー（nestest CPU 9000 / stackwrap 60 /
frame-hash 300 + crc32 を一括突合）。**ローカル緑＝CI 緑**。全チェック MATCH で exit 0、
いずれか不一致で非0。

このスクリプトは Fable transpile を `--noCache` で回す。Fable の project-options
キャッシュが破損すると transpile が CPU ゼロのまま無限ハングする事故があり（52 分止まった。
`--noCache` なら 6 秒で終わる）、その恒久回避を焼き込んである。手で回すときも
`dotnet fable ... --noCache` を付けること。

JS 側で動かす道具（`TraceJs.fs`・`TraceFrames.fs`・`SaveStateJs.fs`・`Crc32Parity.fs`・`BenchJs.fs`）は
Core と同じ project にあり、transpile すると `build/` の直下に同じ名前の `.js` が出る。`.js` はコミットしない。

## 使い方（手動・個別ステップで追う場合）

```bash
# 1) native golden を生成
dotnet build src/FsNes.Core -c Debug
dotnet fsi tools/fable-parity/trace-native.fsx samples/test-roms/nestest.nes 9000 tools/fable-parity/native.trace.txt --nestest

# 2) Core を JS へ transpile（--noCache 必須＝キャッシュ破損ハング回避）
dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache

# 3) JS トレースを生成して diff（全行一致が合格）
node tools/fable-parity/build/TraceJs.js samples/test-roms/nestest.nes 9000 tools/fable-parity/js.trace.txt --nestest
diff tools/fable-parity/native.trace.txt tools/fable-parity/js.trace.txt
```

ずれが出たら: divergence 直前行の PC を `samples/test-roms/nestest.log` で引くと命令が特定できる
→ 該当算術に最小マスク → 2) から再実行 → 全行一致まで反復。

## stackwrap シナリオ（nestest の coverage gap を閉じる）

nestest は SP が $00↔$FF を跨がないため、push8/pop8 の SP±1 wrap は surface しない。
「型的に wrap 確定なのに harness が拾わない」箇所は**踏ませる ROM を作って実証してからマスク**する
（確定原則）。SP 用の合成 ROM は生成スクリプトで作る:

```bash
dotnet fsi tools/fable-parity/make-stackwrap-rom.fsx tools/fable-parity/stackwrap.nes
dotnet fsi tools/fable-parity/trace-native.fsx tools/fable-parity/stackwrap.nes 60 tools/fable-parity/native-sw.trace.txt
node tools/fable-parity/build/TraceJs.js tools/fable-parity/stackwrap.nes 60 tools/fable-parity/js-sw.trace.txt
diff tools/fable-parity/native-sw.trace.txt tools/fable-parity/js-sw.trace.txt
```

## pagecross-jsr シナリオ（前の命令のサイクルが残らないか）

ページをまたぐ読み出し（`LDA $C0FF,X`）のすぐ後に `JSR` を置いて繰り返す。nestest にはこの並びが無く、
またいだ 1 サイクルが `JSR` にも足されるずれを拾えなかった。ROM は `make-pagecross-jsr-rom.fsx` で作る。

## frame-hash トレース（PPU/APU の突合）

CPU の per-step トレースに加え、フレーム粒度の突合モードがある。フレームごとに
FrameBuffer（PPU）と DrainAudio（APU）の FNV-1a 32bit ハッシュを出力して diff する:

```bash
dotnet fsi tools/fable-parity/trace-frames-native.fsx <rom> <frames> native-f.trace.txt
node tools/fable-parity/build/TraceFrames.js <rom> <frames> js-f.trace.txt
diff native-f.trace.txt js-f.trace.txt
```

ハッシュ関数は fsx（ネイティブ uint32 wrap）と `NodeJs.fs`（`Math.imul`＋`>>> 0`）で同一定義。
JS 側の道具も F# だが、ハッシュと 16 進の表示は `Emit` で JS の式のまま置く。Fable の整数に通すと、
Core がマスクし忘れた値まで丸まって、ずれが見えなくなるため。

## CI ゲート

`.github/workflows/build-and-test.yml` の `fable-parity` job が、nestest＋stackwrap の CPU トレース
＋nestest の frame-hash を毎 PR で native↔JS 突合する（diff 不一致で CI が落ちる）＝
Core の変更が Fable-JS 側を silent に壊せない恒久リグレッションゲート。

## 収束の記録（2026-07-04・M1 CPU）

nestest 9000 ステップが全行一致するまでに要したマスクは 20 サイト（Execute.fs 16 / Addressing.fs 4）。
divergence 7 回で収束: SBC `~~~`（32bit NOT 負数化）→ INX/INY → DEX/DEY → ASL/ROL/SLO/RLA（`<<< 1`）
→ INC/DEC/DCP/ISC → AbsoluteX/Y・IndirectY（uint16 インデックス加算）→ JMP 間接ページ境界バグ経路。

**M1.5（follow）**: push8/pop8 の SP±1 は nestest 未実証だったため stackwrap ROM で divergence を実証
（PHA @ SP=00 → native SP=FF / JS SP=-1）してからマスク。ROM 末尾の BRK ループが Interrupt.service の
別実装 push8 の未マスクも surface＝これも実証済みとしてマスク（+3 サイト＝計 23）。

**M2（PPU/APU・2026-07-04）**: 全テスト ROM（apu_mixer/apu_test/dmc_dma/mmc3_test/oam/
sprite_hit/sprite_overflow/vbl_nmi_timing/nestest）＋2048 を 600 フレーム × frame-hash
（FrameBuffer＋DrainAudio）で突合した結果、**divergence ゼロ（50 MATCH / 0 DIVERGE）＝
PPU/APU/mapper にマスク不要**。PPU の loopy v/t 等は NES 意味論として元から `&&&` ビット
フィールド演算で書かれており（15bit レジスタの性質上マスクが本質的に必要）、設計が
JS-safe だった。原則「実証なしにマスクしない」に従い Core 無改変。

## 既知の未実証 gap（silent に無視しない）

- `readWord` の `addr + 1us`／PC 前進の $FFFF 跨ぎ＝ベクタ領域・最上位番地のみの真のエッジ。
  テスト ROM 突合（M2 で 600 フレーム×全 ROM 済・surface せず）や実ゲームで surface したら
  マスクを追加する。

## crc32 parity（bad-header override＝mirror / mapper）

`HeaderOverride.crc32`（bad-header dump を content ハッシュで補正する＝mirror / mapper）は
乗算フリー CRC32 だが、JS の signed int32 化（`&`/`^` の負値化）で崩れ得るため **.NET==JS を実測
ゲート**する。既知4ベクタ（`123456789`/空/`[0x00]`/`0..255`）を JS 側で走らせ、`.NET` 側
`HeaderOverrideTests.fs` と同一リテラルを出すか検証する（CI の fable-parity job に配線・不一致で CI 落ち）:

```bash
dotnet fable tools/fable-parity -o tools/fable-parity/build
node tools/fable-parity/build/Crc32Parity.js   # exit 非0 で不一致
```
