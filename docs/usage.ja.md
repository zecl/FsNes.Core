# FsNes.Core の使い方

[README](../README.ja.md) で名前だけ紹介した API の使い方を説明する。先に README の「クイックスタート」を読んでほしい。

## 名前空間

| 名前空間 | 内容 |
| --- | --- |
| `FsNes.Core` | インターフェイス（`IEmulator`、`ISaveState`、`IBatterySave` など） |
| `FsNes.Core.Emulator` | `NesEmulator` |
| `FsNes.Core.Cartridge` | 読み込みのエラー（`INes.INesError`、`NsfError`） |
| `FsNes.Core.Input` | ボタン（`NesButton`） |
| `FsNes.Core.Bus` | チート（`Cheat`、`CheatCode`） |
| `FsNes.CSharp` | C# 向けの API（`Nes`、`Buttons`、`RomLoadException`） |
| `FsNes.Core.Ppu.Palette` | パレット（`nesColors`、`toAbgr`） |

## `NesEmulator` のインターフェイス

`NesEmulator` は、次のインターフェイスをすべて実装している。使いたいインターフェイスにキャストする。

| インターフェイス | できること |
| --- | --- |
| `IEmulator` | フレームを進める、入力を渡す、画面と音を受け取る |
| `ISaveState` | エミュレータ全体の状態の保存と復元 |
| `IBatterySave` | カートリッジのバッテリ RAM の読み書き |
| `ISoftReset` | リセットボタン |
| `IExpansionInput` | 拡張ポートの周辺機器 |
| `IAudibleChannels` | 鳴らすチャンネルを選ぶ（`AudibleMask`） |
| `IAudioStems` | チャンネルごとの音を別々に受け取る |
| `ISystemPaletteOrder` | 赤を下位バイトに置く（`RedInLowByte`） |
| `ISystemPalette` | 64 色のパレットを差し替える（`SystemPalette`） |

- `ISystemPalette.SystemPalette` はちょうど 64 色。それ以外の長さを渡すと例外になる。
- `ISoftReset.SoftReset()` を NSF に使うと、今の曲を頭から鳴らし直す。
- `IAudioStems`: `StemsEnabled` を `true` にすると、`DrainAudioStems()` が配列を 2 つ返す。1 つ目はミックスした音、2 つ目はチャンネルごとの音。2 つ目は 1 サンプルにつき 5 個で、矩形波 1、矩形波 2、三角波、ノイズ、DMC の順に並ぶ。`StemsEnabled` が `false` の間は空。拡張音源の音は、ミックスした音にだけ入る。

## 入力

`SetInput(player, buttons)` の player は `0` か `1`。それ以外の番号は何もしない。ボタンのビットは README にある。

標準コントローラー以外は `IExpansionInput` で渡す。

| メンバー | 周辺機器 |
| --- | --- |
| `ZapperAttached`、`SetZapper(x, y, trigger)` | ザッパー（光線銃） |
| `PaddleAttached`、`SetPaddle(x, button)` | アルカノイドのパドル |
| `FamilyKeyboardAttached`、`SetFamilyKeys(pressed)` | ファミリーベーシックのキーボード |
| `SetHyperShot(player, run, jump)` | ハイパーショット |
| `SetOekaTablet(x, y, touch, click)` | おえかきキッズのタブレット |
| `SetMicrophone(held)` | ファミコンの 2P コントローラーのマイク |

NES 2.0 ヘッダーにザッパー、パドル、キーボードの指定があれば、ROM を読み込んだときに自動でつながる。Duck Hunt など、ROM の内容から判別できる一部のゲームは、ヘッダーに指定が無くてもつながる。

## セーブステート

- `ISaveState.LoadState` はバイト列を受け取る。内容が壊れていると例外になる。
- `SaveStateDto()`、`LoadStateDto`、`TryLoadStateDto` は、バイト列にせず型のまま保存・復元する。内容が壊れているとき、`LoadStateDto` は例外になり、`TryLoadStateDto` は `Result` でエラーを返す。
- `SaveStateDtoReusing(prev)` は、前のステートの配列をできるだけ再利用する。毎フレーム保存するときに使う。渡した `prev` は、その後使わないこと。
- `SaveStateDto.FormatVersion` は、セーブステートの形式のバージョン。ほとんどは 24。追加のデータが必要なものだけ番号が上がる（VRC6 が 25、MMC5 が 26 と 27、Sunsoft 5B が 28）。24 から 28 まではどれも読める。それ以外のバージョンはエラーになる。
- 保存したときと同じ ROM が必要。別の ROM のステートを読み込むとエラーになる。
- .NET 版と Fable 版は、お互いのステートを読み込める。CI（`fable-parity`）で、nestest を 300 フレーム動かして片方で保存し、もう片方で読み込んで、続きの 60 フレームが一致することを両方向で確認している。ほかのゲームはこの確認に入っていない。

## バッテリセーブ

`BatterySave.savPath romPath` は、バッテリセーブの標準の保存先を返す。ROM と同じフォルダで、拡張子を `.sav` に変えたパスになる。セーブデータのバイト列は `IBatterySave.TrySaveBattery` と `TryLoadBattery` でやり取りする。読み込みは最初の `RunFrame` より前に行う。起動時にセーブを確認するゲームがあるため。ファイルへの書き込みは、呼び出す側で行う。

## チート

`NesEmulator.SetCheats(codes: Bus.CheatCode[])` でチートを有効にする。空の配列を渡すと無効になる。

コードは `FsNes.Core.Bus` の `Cheat` で作る。どれも `Result` を返す。

- `Cheat.decodeGameGenie` は、ゲームジーニーの 6 文字か 8 文字のコードを受け取る。
- `Cheat.decodeRaw` は、16 進数の `アドレス:値` を受け取る。
- `Cheat.parse` は、どちらでも受け取る。

## アイドルスキップ（.NET だけ）

`IdleSkip` はデフォルトでオン。ゲームが次のフレームを待っているだけのループを早送りする。ベンチの `--no-idle-skip` でオフにできる。

## Fable では使えないもの

`LoadRom`、`IdleSkip`、`LastSteps` は Fable では使えない。`LoadRom` の代わりに `LoadRomBytes` を使う。`FsNes.CSharp` も .NET だけ。

## ベンチと動作の比較

- ベンチ: [`tools/bench/README.md`](../tools/bench/README.md) を見てほしい。
- JavaScript 版のベンチ:

```sh
dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache
node tools/fable-parity/build/BenchJs.js
```

- .NET 版と JavaScript 版の動作の比較（CI と同じ）: `dotnet fsi tools/fable-parity/run-parity.fsx`

## テスト ROM

リポジトリに ROM は含まれていない。ダウンロードするには:

```sh
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest   # 全部なら --suite full
```

TASVideos の 156 本をそれぞれ CI のどのテストで確認しているかは [`docs/nes-accuracy-tests.md`](nes-accuracy-tests.md) にある。
