# frame-diff

書き換えの前と後で、ゲームを同じ入力で回したときの画面と音を比べる。

ROM は repo にも CI にも入れない。手元のフォルダを `--roms` で渡す。

```
dotnet fsi tools/frame-diff/compare.fsx --base <比べる前の git ref> --roms <ROM のフォルダかファイル> [--head <git ref>] [--frames 3000] [--out <CSV の置き場>]
```

- `--base` の版を一時的な worktree に出し、`--head` の版（省略すると作業ツリー）と両方で建てて回す。
- 入力は `FrameDiff.buttonsAt` で決まる。最初の 60 フレームは何も押さず、1800 フレームまでは 120 フレームごとに Start を押し、そのあとは 8 フレームごとに方向と A/B を決まった乱数で替える。
- フレームごとに画面（FrameBuffer）と音（そのフレームに出た sample）の FNV-1a 64 を CSV に書く。
- 最後に ROM ごとの表を出す。画面と音それぞれが最初にズレたフレームと、ズレたフレームの数。1 本でもズレたら exit code 1。

ズレたフレームの前後を見るときは、`--out` で残した CSV の `before/<ROM>.csv` と `after/<ROM>.csv` を並べる。

前と後で値が違っても、それだけで後が間違いとは限らない。何が違ったかを特定し、どちらが仕様（nesdev wiki など）に合うかを確かめる。