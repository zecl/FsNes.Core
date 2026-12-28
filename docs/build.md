# ビルドの決まり

`src/FsNes.Core/FsNes.Core.fsproj` にはコメントを書かないので、参照とファイルの並びの理由はここに書く。

## Thoth.Json は条件を付けずに参照する

- Thoth.Json は Fable（JS）で建てたときのセーブステートの直列化に使う（`Emulator/SaveState.fs` の `#if FABLE_COMPILER` の側）。.NET では `#else` の System.Text.Json を使い、Thoth は open しない。
- 参照に `DefineConstants.Contains(FABLE_COMPILER)` の条件を付けても効かない。Fable がプロジェクトを読むときに、`FABLE_COMPILER` を MSBuild の定数に入れないため。

## ファイルの並び

- `FastArray.fs` は何にも依存しないので先頭に置く。PPU とマッパーの両方が使う。境界チェックを通さずに配列を読むので、毎サイクル通る経路だけで使う。
- `Ppu/Palette.fs` は `Ppu/PpuBus.fs` が既定のパレットに使うので、その前に置く。
