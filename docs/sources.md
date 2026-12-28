# 出典

FsNes.Core の値と振る舞いを、どの資料から決めたかの一覧。コードにはコメントを書かないので、根拠はここにまとめる。README を書くときの素材にもする。

- 一次資料は nesdev wiki（https://www.nesdev.org/wiki/ ）と部品のデータシート。エミュレータのソースは出典にしない。
- 「仕様に無い」と書いた値は、資料に数値が無く、この実装で決めたもの。決め方も書く。
- wiki のページは書き換わる。確かめた日は 2026-12-09。

## ヘッダの補正（`Cartridge/HeaderOverride.fs`）

ヘッダが実物の基板と合わない ROM を、CRC32 で見分けてマッパー・submapper・ミラーを差し替える。

出典: NES 2.0 XML Database（NewRisingSun）の nes20db-2026-09-26。

- 配布元: nesdev forums の「NES 2.0 XML Database」 https://forums.nesdev.org/viewtopic.php?p=310787 （添付の nes20db-2026-09-26.7z）
- 読んだ写し: https://github.com/Eggmansworld/Eggmans_NRSVault_Mini/blob/36cfdfeb1161b015cc122ec215e92e4ef9c5fda4/files/nes20db.xml （`<nes20db date="2026-09-26">`）

照らし方:

- 表の CRC32 は、その `<game>` の `<rom crc32>`。ヘッダを除いた PRG と CHR をつないだ全体の CRC32 で、`HeaderOverride.contentCrc32` と同じ計算。
- タイトルは `<game>` の頭のコメント（No-Intro の名前）。版（rev0 / rev1）もここで見分ける。
- `mirroring="H"` は横ミラー（縦に並べる）、`"V"` は縦ミラー。nes20db では縦スクロールの Ice Climber が H。NES 2.0 のヘッダの byte 6 bit 0 の 0 / 1 に当たる（https://www.nesdev.org/wiki/NES_2.0 ）。
- 確かめ直すときは、xml を `crc32="<8 桁>"` で検索し、続く `<pcb>` を読む。

表の「補正」の列は、コードがヘッダの代わりに使う値。空欄はヘッダの値のまま。

| CRC32 | nes20db のタイトル | nes20db の pcb | 補正 |
|---|---|---|---|
| BDE3AE9B | ドラえもん | mapper 66 / sub 0 / V | ミラー 縦 |
| 84382231 | Punch-Out!! Prize Edition | mapper 9 / sub 0 / H | mapper 9 |
| D343C66A | Famicom Jump: 英雄列伝 | mapper 16 / sub 4 / H | sub 4 |
| 33B899C9 | Dragon Ball: 大魔王復活 | mapper 16 / sub 4 / H | sub 4 |
| BFC7A2E9 | Dragon Ball 3: 悟空伝 (rev1) | mapper 16 / sub 4 / H | sub 4 |
| 3F15D20D | Famicom Jump II: 最強の7人 | mapper 153 / sub 0 / H | mapper 153 |
| DCB972CE | Magical タルるートくん: Fantastic World!! (rev1) | mapper 159 / sub 0 / H | mapper 159 |
| B7F28915 | Magical タルるートくん 2: 魔法大冒険 | mapper 159 / sub 0 / H | mapper 159 |
| E170404C | SD Gundam 外伝 - Knight Gundam 物語 (rev0) | mapper 159 / sub 0 / H | mapper 159 |
| AEBD6549 | 爆笑!! 人生劇場 3 | mapper 48 / sub 0 / H | mapper 48 |
| 0C47946D | ちびまる子ちゃん: うきうき Shopping | mapper 210 / sub 1 / V | mapper 210 / sub 1 |
| 1DC0F740 | ワギャン Land 2 | mapper 210 / sub 2 / V | mapper 210 / sub 2 |
| C6ADD8C5 | Valkyrieの冒険: 時の鍵伝説 | mapper 206 / sub 1 / H | mapper 206 |
| 7678F1D5 | 不動明王伝 | mapper 207 / sub 0 / H | mapper 207 |
| 87D7CAF0 | Family Computer Othello (rev0) | mapper 185 / sub 6 / H | mapper 185 / sub 6 / ミラー 横 |
| 0F141525 | Arkanoid II: Revenge of Doh | mapper 152 / sub 0 / H | mapper 152 |
| 026C5FCA | 聖闘士星矢: 黄金伝説 | mapper 152 / sub 0 / H | mapper 152 |
| BDA8F8E4 | ゲゲゲの鬼太郎 2: 妖怪軍団の挑戦 | mapper 152 / sub 0 / H | mapper 152 |
| B1A94B82 | Pocket Zaurus: 十王剣の謎 | mapper 152 / sub 0 / H | mapper 152 |
| 7BB5664F | Super Xevious: Gampの謎 | mapper 206 / sub 0 / H | mapper 206 |
| A7B0536C | Don Doko Don 2 | mapper 48 / sub 0 / H | mapper 48 |
| 37B62D04 | Ys III: Wanderers from Ys | mapper 118 / sub 0 / H | mapper 118 |
| FCDACA80 | Elevator Action (rev0) | mapper 0 / sub 0 / H | ミラー 横 |
| 20F98977 | City Connection | mapper 87 / sub 0 / V | ミラー 縦 |
| D1691028 | Devilman | mapper 154 / sub 0 / H | mapper 154 |

補正の値は、どの行も nes20db の pcb と食い違わない。補正の列に無い項目（たとえば Valkyrie の sub 1）は、ヘッダの値をそのまま使う。

マッパーの中身は nesdev wiki の各ページ（`INES_Mapper_<3 桁>`）による。次の行は wiki のページでもゲーム名が確かめられる。

- Othello (J) は mapper 185 の表にある: https://www.nesdev.org/wiki/INES_Mapper_185 （CNROM のページへ転送される）
- Arkanoid 2 (J) と Gegege no Kitarou 2 は mapper 152 の例にある: https://www.nesdev.org/wiki/INES_Mapper_152
- Don Doko Don 2 は mapper 48 の 6 本にある: https://www.nesdev.org/wiki/INES_Mapper_048
- Ys III は TKSROM（mapper 118）の唯一のゲーム: https://www.nesdev.org/wiki/TKSROM

## WRAM の有無（`Cartridge/INes.fs`）

NES 2.0 のヘッダの byte 10 は、電池の無い WRAM（下位 4 ビット）と電池付きの WRAM（上位 4 ビット）の大きさを書く。両方 0 で電池の印も無ければ、WRAM を付けない。出典は https://www.nesdev.org/wiki/NES_2.0 。

- 効かせるのは mapper 0・1・4・10・118・155 だけ。mapper 5 と BNROM は、ヘッダが書いた大きさにする（「MMC5 のバンク」と「BNROM」の節）。ほかのマッパーは今までどおり 8 KB を付ける
- iNES 1.0 のヘッダは WRAM の大きさを書かないことが多いので、今までどおり 8 KB を付ける
- WRAM の無い番地を読むと open bus の値を返す（`MapperState.noPrgRamRead`）。`Bus.fs` が WRAM を止めているときに返す値と同じ
- 確かめた ROM: Holy Mapperel 0.02（https://github.com/pinobatch/holy-mapperel ）の、WRAM の無い mapper 0・1・4・118 の 12 本

## IPS と BPS のパッチ（`Cartridge/SoftPatch.fs`）

確かめた日は 2026-12-27。

IPS の出典: https://zerosoft.zophar.net/ips.php

- 頭は `PATCH`、終わりは `EOF`。
- 1 件は、位置 3 バイト・長さ 2 バイト・中身。どちらも上の桁から並ぶ。
- 長さが 0 の件は、続く 2 バイトの回数だけ、次の 1 バイトを繰り返す。

BPS の出典: byuu（Near）の BPS の仕様 https://www.romhacking.net/documents/746/ 、読んだ写し https://github.com/blakesmith/rombp/blob/master/docs/bps_spec.md

- 頭は `BPS1`。元の大きさ・先の大きさ・付記の大きさ・付記が続く。
- 数は下の桁から 7 bit ずつで、最後のバイトだけ bit7 を立てる。続きがあるたびに 1 を足して読む。
- 命令は `種類 | ((長さ - 1) << 2)`。0 は元の同じ位置から、1 はパッチの中身から、2 は元の別の位置から、3 は書き終えた所から写す。2 と 3 の位置は前の続きからの差で、bit0 が符号。
- 最後の 12 バイトは、元・先・パッチの CRC32。パッチの CRC32 は、最後の 4 バイトを除いた全体から出す。

仕様に無い値:

- IPS の `EOF` のあとに 3 バイトあれば、できあがりをその長さに切り詰める。上の IPS の資料には無い、あとから広まった形で、書いてある資料は確かめられていない。
- できあがりの大きさの上限は、元の 4 倍と 1 MB の大きいほう（`limitFor`）。壊れたパッチが大きなメモリを取らないように、この実装で決めた。

## 周辺機器を挿す ROM（`Cartridge/HeaderOverride.fs`）

CRC32 で見分けて、最初から周辺機器をつなぐ。出典は上と同じ nes20db の `<expansion type>`。番号の意味は NES 2.0 の Default Expansion Device の表（https://www.nesdev.org/wiki/NES_2.0 ）。

| CRC32 | nes20db のタイトル | expansion | 周辺機器 |
|---|---|---|---|
| 980BE936 | Hyper Olympic | 18（$12） | Konami Hyper Shot |
| 24598791 | Duck Hunt | 8（$08） | Zapper |
| FF24D794 | Hogan's Alley | 8（$08） | Zapper |
| 5112DC21 | Wild Gunman (rev1) | 8（$08） | Zapper |
| 0F141525 | Arkanoid II: Revenge of Doh | 17（$11） | Vaus（Arkanoid のパドル） |
| F7606810 | Family BASIC (v2.0) | 35（$23） | Family BASIC Keyboard |

## Bandai の EEPROM（`Mapper/SerialEeprom.fs`）

- 開始・停止・ACK・上の桁から送る順・読み出しで SCL の立ち下がりに次の bit を出すこと: ST M24C01/M24C02 のデータシート DS9398 https://www.st.com/resource/en/datasheet/m24c02-r.pdf
- 24C02（mapper 16 の LZ93D50）の 16 バイトのページ: 同じ DS9398
- 24C01（mapper 159）が Xicor X24C01 で、ゲームは下の桁から送るつもりで書いているがチップは上の桁から受けること: https://www.nesdev.org/wiki/INES_Mapper_159 と https://www.nesdev.org/wiki/Talk:INES_Mapper_159
- X24C01 の 4 バイトのページ: Xicor 1990 Data Book の X24C01 https://bitsavers.trailing-edge.com/components/xicor/1990_Xicor_Data_Book.pdf#page=129
- FCG のレジスタと EEPROM の読み書きの番地: https://www.nesdev.org/wiki/INES_Mapper_016
- EEPROM の中身はバッテリセーブとして `NesMachine.trySaveBattery` / `tryLoadBattery` で取り出し・戻す。

## MMC5 の ExRAM（`Mapper/Mapper5.fs`）

- `$5104` のモードと、CPU から書けるかどうか: https://www.nesdev.org/wiki/MMC5
- モード 0 / 1 で描画していないときの書き込みを捨てる: wiki は「無視されるか、その番地が壊れる」と書き、V-blank 中に書くならモード 2 に切り替えるよう勧めている。捨てるほうを採った。

確かめる試験 ROM: Quietust の `exram/mmc5exram.nes`。モード 2 の ExRAM に写したプログラムを動かす。画は ROM の中の表と CHR から計算したものと比べる。右端の 8 ドットは、スプライト 0 の当たりを待つループの抜け方で 2 通りになるので、比べない。

## マッパーの試験 ROM（Holy Mapperel 0.02）

マッパー 0・1・2・3・4・7・9・10・11・28・34・66・69・78・118・180 の 40 本。どれも同じプログラムで、ヘッダと大きさだけが違う。見つけたマッパーの番号、PRG・WRAM・CHR の大きさ、読み書きの結果、細かい試験の結果を画面に出す。

- 配布元とソース: https://github.com/pinobatch/holy-mapperel （zlib License）
- 答えは ROM の名前から作る。名前の決め方は `tools/make_roms.py`、画面の行の作り方は `src/main.s` にある
- 細かい試験の 4 桁は WRAM・PRG・IRQ・CHR の順で、0 が異常なし
- `M0_P32K_CR32K_V` の CHR は 8 KB と出る。NROM には CHR のバンクを切り替える仕組みが無いので、32 KB 積んでいても 8 KB しか見えない
- 名前に CHR が無い 9 本は、CHR RAM 8 KB のもの
- IRQ は、来るかどうかだけを大まかに見る。時刻の正確さは見ない
- バスの衝突は見ない

## マッパーの試験 ROM（little-things-nes 20.10）

Damian Yerrick の小さいプログラムを集めた zip のうち、答えが説明書きかソースに書いてある 11 本を使う。

- 配布元とソース: https://github.com/pinobatch/little-things-nes
- BNTest（mapper 34・7）: 512 KB の 16 バンクが `0123456789ABCDEF` と見え、ネームテーブルは横ミラーが `00220022`、縦が `01010101`、1 画面が `00004444`。README の値
- fme7acktest（mapper 69）: IRQ は `$0D` への書き込みで取り下げる。README にある実機の結果（l_oliveira）で、https://www.nesdev.org/wiki/Sunsoft_FME-7 にも同じことが書いてある。`$0E`・`$0F` で取り下げないことは、どちらにもはっきりとは書かれていない。wiki で取り下げの働きが書いてあるのが `$0D` だけなので、そう読んでいる
- fme7ramtest（mapper 69）: WRAM が 8 KB なら、16 個のバンクが全部 `C0`。README の値
- test78（mapper 78）: レジスタの bit3 が 0 のときと 1 のときに、4 枚のネームテーブルを読んだ 8 桁。1 画面の切り替えは `00001111`、横と縦の切り替えは `00110101`。`src/main.s` の手順から計算した。1 画面の A と B が逆でも同じ値になるので、それは単体の試験で見る
- test28（mapper 28）: 自動試験のあとにリセットを押し、`PASS!` と出れば合格。512 KB と 1 MB の 2 本

使わない ROM: test78 の iNES 1.0・submapper 0・2 の 3 本は、決まった答えが無い。

## Sunsoft 5B 音源（`Mapper/Fme75BAudio.fs`）

出典: https://www.nesdev.org/wiki/Sunsoft_5B_audio

- 音は CPU のクロックで動く（Frequency = Clock / (32 × Period)）。`TickCpuCycle` は 16 CPU クロックごとに各チャンネルのカウンタを 1 進め、周期の値に届いたら 0 に戻して高低を入れ替える。
- 音量 0 は無音。
- DAC は対数で、5 bit の信号の 1 段が 1.5 dB。4 bit の音量レジスタの 1 段は 2 段分なので 3 dB。
- 3 つの音は線形に足す。
- ノイズ: `$06` の 5 bit が周期で、32 × 周期 の CPU クロックごとに 17 bit の LFSR を 1 つ進める。タップは 16 と 13。コードは右へ送る書き方なので、bit0 と bit3 の XOR を bit16 に入れ、bit0 を出す。
- エンベロープ: `$0B-$0C` の 16 bit が周期で、16 × 周期 の CPU クロックごとに 1 段（1.5 dB）、32 段で 1 回。形は `$0D` の下 4 bit で、`$0D` に書くと頭から始まる。`$08-$0A` の bit4 を立てたチャンネルが、4 bit の音量の代わりに使う。
- 音量 v の段は 2v + 1。段 0 と 1 は無音。
- `$07` の bit 0〜2 が矩形波、bit 3〜5 がノイズを止める。止めた側は「ずっと上」として扱い、両方が上のときだけ鳴る（AND）。両方止めると、音量のまま一定に出る。
- 周期 0 は 1 と同じ。

仕様に無い値:

- ノイズの LFSR は、音量 0 や `$07` で止めたあいだも進める。止めたあいだに位相が止まると、戻したときの音が変わるため。
- エンベロープは、`$0D` に初めて書くまで止まっている。使わないゲームのセーブの形を変えないため。`$0D` に書くと頭から始まるので、止めていても書いたあとの音は変わらない。
- LFSR の最初の値 1。
- `Sunsoft5BDac.levels` の最大 177。表の中の比だけに意味があり、APU との大きさの比は `ExpansionVolume.Sunsoft5B` で決まる。
- 表の残りは、177 から 1 段ごとに 1.5 dB 下げて四捨五入した値。段 2〜31 は 177 × 10^(−1.5 × (31 − 段) / 20) を四捨五入（0.5 は切り上げ）、段 0 と 1 は 0（`Fme75BAudioTests` も同じ式で照らす）。

## MMC5 の音源（`Mapper/Mmc5Audio.fs`）

出典: https://www.nesdev.org/wiki/MMC5_audio

- 矩形波 2 つ（`$5000-$5003`・`$5004-$5007`）は APU の矩形波と同じ作り。違いは、スイープが無いこと、周期が 8 より短くても消えないこと、レングスが APU の 2 倍の速さで減ること。
- エンベロープとレングスは 240 Hz で進み、`$4017` には左右されない。CPU のクロックを 240 で割った 7457 サイクルごとに進める。ページには M2 を 7424 で割る（241 Hz）という推定もあるが、実機では確かめられていないと書いてあるので使わない。
- 音の向きは APU と逆で、大きさは APU と同じ。矩形波 1 つは `ExpansionVolume.Mmc5Pulse`。
- `$5011` に 0 でない値を書くと PCM の値になる。0 を書くと値は変わらず、`$5010` の bit7 が立っていれば IRQ になる。`$5010` を読むと bit7 で分かり、読むと消える。
- `$5015` は下の 2 bit だけ。読むと、レングスが残っているチャンネルの bit が立つ。

仕様に無い値と、決めたこと:

- PCM の大きさに数字は無く、「同じ入力なら APU と同じ」とだけある。APU の DMC が 127 のときの大きさ（0.574）を 127 で割り、1 段を 0.00452 とした（`ExpansionVolume.Mmc5Pcm`）。
- PCM は 0 から始める。ページには `$EF` か `$FF` を見たとあるが、使わないゲームの音まで片側へ寄るので合わせていない。
- `$5010` を読んだときの bit0 は 1 にする。ページに、MMC5A の電源を入れた直後の値が `$01` とある。`$5015` の上の 6 bit は書かれていないので 0 にする。
- PCM の読み出しモード（`$5010` の bit0。`$8000-$BFFF` を読んだ値が PCM になる）は入れていない。このモードのあいだ `$5011` に書いても効かないことだけ合わせた。
- 矩形波か PCM を使い始めるまで、音源の時計は止めておく（`Mmc5Audio.Running`）。使わないゲームで APU をまとめて進めるため。

セーブは `Mmc5Audio` の欄に入れる。音源に何か書いたあとのセーブだけ版を 27 にする（`Mmc5AudioFormatVersion`）。前の版の Core は音源の状態を黙って落とすので、版で断らせる。

## おえかきタブレット（`Input/OekaTablet.fs`）

出典: https://www.nesdev.org/wiki/Oeka_Kids_tablet

- `$4016` の bit0（strobe）と bit1（advance）、`$4017` の bit2（準備完了）と bit3（データ）。
- 18 bit を上の桁から: X 8 bit、Y 8 bit、触れている、押している。
- 座標の縮め方: X = x × 240 / 256、Y = y × 256 / 240。
- wiki の bit2 の説明と、読み方の手順（advance を立てたら bit2 が 0 になるのを待ち、下ろしたら 1 になるのを待つ）は逆になっている。手順のほうに合わせた。ゲームも `AND #$04` で bit2 を待つ。

## IRQ のカウンタ

### Jaleco SS88006（mapper 18、`Mapper/JalecoSs88006Irq.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_018

- `$E000-$E003` の下位 4 bit で reload を 4 つに分けて書き、`$F000` で reload をカウンタへ移す。`$F000` と `$F001` の書き込みで IRQ を下ろす。
- `$F001`: bit0 が有効、bit1 が 12 bit、bit2 が 8 bit、bit3 が 4 bit。優先は 4 > 8 > 12 で、どれも無ければ 16 bit。
- CPU サイクルごとに 1 減り、選んだ幅の外へ借りが出たとき（4 bit なら $1230 → $123F）に IRQ。幅より上の bit は変わらない。reload が 0 なら最初の 1 回で IRQ になる。

### Irem H3001（mapper 65、`Mapper/IremH3001Irq.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_065

- `$9003` の bit7 が有効。`$9005` が reload の上位、`$9006` が下位で、カウンタは変えない。`$9004` で reload をカウンタへ移す。
- 0 に届いたら IRQ。0 で止まり、有効のまま残る。`$9003` と `$9004` の書き込みで IRQ を下ろす。

### Sunsoft-3（mapper 67、`Mapper/Sunsoft3Irq.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_067

- `$C800` を 2 回書く（1 回目が上位、2 回目が下位）。どちらを書くかのトグルは `$D800` の書き込みで戻る。
- `$D800` の bit4 で数える。$0000 → $FFFF で自分を止めて IRQ。
- IRQ を下ろすのは A11 が 0 の番地（`$8000` を `$8800` で見る）への書き込み。`$D800` では下ろさない。

### Sunsoft FME-7（mapper 69、`Mapper/Fme7Irq.fs`）

出典: https://www.nesdev.org/wiki/Sunsoft_FME-7

- コマンド `$D` の bit7 がカウンタの有効、bit0 が IRQ の有効。`$E` が下位、`$F` が上位で、ラッチを通さずカウンタに直に書く。
- $0000 → $FFFF で IRQ。`$D` の書き込みで IRQ を下ろす。

### Bandai FCG / LZ93D50（mapper 16・153・159、`Mapper/BandaiFcgIrq.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_016 、https://www.nesdev.org/wiki/INES_Mapper_153 、https://www.nesdev.org/wiki/INES_Mapper_159

- FCG-1/2（submapper 4）はカウンタに直に書く。LZ93D50（submapper 5）は `$800B` / `$800C` でラッチに書き、`$800A` でカウンタへ移す。
- wiki の文: 数えているあいだ M2 ごとに 1 減る。0 を持っているときに IRQ。`$x00A` の書き込みで IRQ を下ろす（LZ93D50 はラッチをカウンタへ写す）。0 を持ったまま `$x00A` で数えはじめたら、すぐ IRQ。
- 組み方: `TickCpuCycle` は 1 減らしてから 0 かを見る。`SetControl` は IRQ を下ろし、ラッチを写し、有効を替えてから 0 かを見る。0 の次は $FFFF へ回り、IRQ は下ろすまで残る。wiki は 0 のあとに止まるかを書いていないので、数え続ける。
- mapper 153 と 159 の IRQ は、wiki のとおり mapper 16 の submapper 5 と同じ。
- mapper 153 の外側の 256 KB は `$8000-$8003` の bit0 で選ぶ（ゲームは 4 つに同じ値を書く）。`$800D` の bit5 が PRG-RAM の有効。

### Taito TC0690（mapper 48、`Mapper/Mapper48.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_048

- MMC3 と同じ数え方で、reload は $FF と XOR した値。`$C002` で有効、`$C003` で無効にして IRQ を下ろす。
- IRQ は MMC3 より遅れて出る。

仕様に無い値:

- `Mapper48.IrqDelayCpuCycles = 4`。wiki は「約 4 CPU サイクル」と書き、ゲームごとに少しずつ違うとも書いている。4 に決め、submapper で分けていない。

## CNROM の CHR の保護（mapper 185、`Mapper/Mapper185.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_185 （CNROM のページへ転送される）、https://www.nesdev.org/wiki/NES_2.0_submappers の「185: CNROM used to selectively disable CHR-ROM」

- 書いた値の bit0 が CS2、bit1 が CS1。submapper 4 / 5 / 6 / 7 では、下位 2 bit が 0 / 1 / 2 / 3 のとき CHR が有効。
- 書き込みはバスの衝突で ROM の値と AND になる。

- CHR が無効のとき、パターンの読み出しは open bus（wiki は「理屈ではアドレスの下位、実物はまちまち」と書く）。この実装は $01 を返す。
- submapper 0（どの値で有効になるか分からない）は、wiki の submapper のページのとおり、リセットのあと CPU が `$2007` を読む最初の 2 回に $FF を返す。CHR は切り離さない。CNROM のページは同じ見分け方を「最初の 2 回は CHR を無効にする」と書いているが、CPU に見える値が決まっている submapper のページの書き方を採った。数えるのは実際に読んだときだけ（同じドットで続けた読みは PPU が無視するので数えない）。

## Action 52 系（mapper 228、`Mapper/Mapper228.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_228

- 書き込みの番地で決まる: A13 がミラー、A12-A11 が PRG のチップ（0・1・3。2 は無い）、A10-A6 が 16 KB のバンク、A5 がバンクの大きさ、A3-A0 が CHR の上位。データの bit1-0 が CHR の下位。
- 電源を入れたときは `$8000` に $00 を書いた状態。

仕様に無い値:

- チップ 2 を選んだときの読み出し。wiki は「つながっていない」とだけ書く。この実装は open bus として番地の上位バイト（`addr >>> 8`）を返す。

## Action 53（mapper 28、`Mapper/Mapper28.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_028

- `$5000-$5FFF` に書いた値の bit7 と bit0 でレジスタ `$00`・`$01`・`$80`・`$81` を選び、`$8000-$FFFF` に値を書く。
- `$00` は 8 KB の CHR RAM のバンク（2 bit）、`$01` は内側の PRG（4 bit）、`$81` は外側の PRG（32 KB 単位）。
- `$80` は bit1-0 がミラー、bit3-2 が PRG のモード（0・1 は 32 KB、2 は `$8000` 固定、3 は `$C000` 固定）、bit5-4 がゲームの大きさ（32・64・128・256 KB）。大きさのぶんだけ外側の下位を内側で置き換える。固定の側は外側だけで決まる。
- ミラーが 1 画面のときだけ、`$00` と `$01` への書き込みの bit4 がミラーの bit0 になる。
- CHR RAM は 32 KB。NES 2.0 の byte 11 に大きさがあれば、それに合わせる。PRG-RAM とバスの衝突は無い。

仕様に無い値:

- 電源を入れたときに決まっているのは、最後の 16 KB が `$C000` に出ることだけ。この実装は外側を $FF、ほかを 0 にする。

## Zapper（`Input/Zapper.fs`）

出典: https://www.nesdev.org/wiki/Zapper

- `$4016` / `$4017` の bit3 が光（0 で見えた）、bit4 がトリガ。wiki ではトリガは半分引いたとき 1、離したときと引き切ったときは 0 で、半分引いてから約 100 ms で 0 に戻る。
- この実装はトリガを押した・押していないの 2 値で受け、押しているあいだ bit4 を 1 にする。半分引きと引き切りは区別しない近似。
- 光が見えている長さ: 白で 26 ライン、明るい灰で 24 ライン、暗い灰で 19 ライン。

仕様に無い値:

- 白・明るい灰・暗い灰・それ以外を分ける輝度の境目 49 / 134 / 213。wiki に数値は無い。パレットの灰（98 / 171 / 255）と黒の中点から出した。

## アルカノイドのパドル（`Input/Paddle.fs`）

出典: https://www.nesdev.org/wiki/Arkanoid_controller

- NES 版は `$4017` の bit3 がボタン、bit4 が位置。ポート 1 に挿したとき（`NesPort1`）は、同じ並びが `$4016` に出る。Famicom 版は `$4016` の bit1 がボタン、`$4017` の bit1 が位置。
- 位置は上の桁から、反転して送る。ボタンはストローブに関係なくそのまま出る。
- つまみを左へ回すと値が減り、右へ回すと増える。
- 幅はおよそ $140 段で、8 bit で読むと $A0 段。`Paddle.Steps = 0xA0`。
- アルカノイドII が期待する 8 bit の範囲は、普通のパドルで $4D〜$E2、小さいパドルで $4D〜$F2。wiki は、$A0 段では小さいパドルが右のワープに届かないと書いている。

仕様に無い値:

- 起点 `Paddle.Left = 0x4D`。実物は中心を合わせるつまみで起点が動く。アルカノイドII の普通のパドルの範囲がすべて届くよう、その左端に合わせた。アルカノイド（1 作目）の範囲 $62〜$02 とは合わせていない。

## ファミコンの 2P のマイク（`Input/Microphone.fs`）

出典: https://www.nesdev.org/wiki/Standard_controller 、https://www.nesdev.org/wiki/Controller_reading 、https://www.nesdev.org/wiki/Input_devices （確かめた日は 2026-12-27）

- `$4016` を読むと、その場のマイクの状態が D2 に 1 bit で出る。`$4017` には出ない。
- OUT0（ストローブ）の影響を受けない。ボタンの読み出しも進めない。
- ゲームは、値が 0 から 1、1 から 0 に変わるのを見ることが多い。1 のままでは声と数えないゲームがあるので、声を出しているあいだも 0 と 1 の両方を返す。
- 値の向きが逆の個体があるらしい、と wiki にある。この実装は、声が無いときを 0 にする。

仕様に無い値:

- 声を出しているあいだの波の形。wiki には、周期・しきい値・回路の数字が無い。ここからは自分たちで決めた。
- 声を、0 と 1 が同じ長さで入れ替わる波にする。半周期は PPU の 12969 ドット（`HalfWaveDots`。CPU の 4323 サイクル、約 2.4 ms）で、高さは約 207 Hz。マイクの線にはその場の音が 1 bit で出るので、人の声くらいの高さで動かす。本物の声や息の波形を測ったものではない。
- 値は、読んだ時刻だけで決まる。時刻は `$2007` と同じ数え方（`PpuRegisters.dotStamp`、フレーム × 89342 ＋ ライン × 341 ＋ ドット）で、`$2007` の節にある。覚えておく値が増えないので、セーブの形は変わらない。
- 半周期の選び方: ゲームが 1〜8 コマおきに読むとして、どの間隔でも波の同じ所ばかりを読まない長さを、100〜335 Hz の範囲で計算して探した。12969 では 1 コマに約 31/9 周期進み、読む所が 1 周期の 9 分の 1 ずつずれた 9 か所に散る。1〜8 コマおきのどれでも、同じ値が続くのは 5 回まで。
- 9 コマおきに同じ所で読むゲームには、変化がほとんど見えない。1 コマの中で続けて読むゲームには、2.4 ms より長く見ていれば変化が見える。ゲームごとの読み方は調べていない。

## ファミリーベーシックのキーボード（`Input/FamilyKeyboard.fs`）

出典: https://www.nesdev.org/wiki/Family_BASIC_Keyboard

- `$4016` の書き込み: bit0 で 0 行目に戻す、bit1 で列を選ぶ（1 → 0 で次の行へ進む）、bit2 でキーボードを有効にする。
- `$4017` の bit4〜1 に、選んだ行と列の 4 つのキーが出る。押されているキーは 0。
- `FamilyKeyboard.keys` の並び（9 行 × 列 2 つ × 4 キー）は wiki のキーの表どおり。表の bit1 が各組の先頭になる。

## VRC7 音源（`Mapper/Vrc7Audio.fs`）

出典: https://www.nesdev.org/wiki/VRC7_audio

- レジスタ: $00〜$07 が自分で作る音色、$10〜$15 が F-Number の下位、$20〜$25 が F-Number の上位・オクターブ・キーオン・サステイン、$30〜$35 が音色と音量。
- 組み込みの 15 音色（`patchRom`）は wiki の表の値と 1 バイトずつ一致する。
- 合成（位相・エンベロープ・対数の sin と指数の表）はこの実装で書いたもので、wiki の数値を写したものではない。

## パレット（`Ppu/Palette.fs`）

出典: https://www.nesdev.org/wiki/PPU_palettes

- DEFAULT（`nesColors`）: wiki の `File:2C02G_J_wiki.pal` の先頭 64 色（強調なし）。
- RGB PPU（`rgbPpu`）: 2C03 / 2C05 の表で、各色の 3 bit を 255 × D / 7 にして四捨五入した値。64 色とも一致する。
- VIVID と MONO: wiki の「NTSC video」の端子電圧から、この実装で計算した色（https://www.nesdev.org/wiki/NTSC_video ）。ページの例のコードは写していない。

## 白黒と色の強調（`Ppu/PpuState.fs`、`Ppu/Ppu.fs`、`Ppu/Palette.fs`）

出典: https://www.nesdev.org/wiki/PPU_registers 、https://www.nesdev.org/wiki/PPU_palettes 、https://www.nesdev.org/wiki/Colour_emphasis 、https://www.nesdev.org/wiki/NTSC_video

- `$2001` の bit0 は白黒。色の番号と $30 の AND を取る。`$2007` で読むパレットの値も同じになり、RAM の中身は変わらない。
- bit5 が赤、bit6 が緑、bit7 が青の強調（NTSC）。選んだ色のほかの 2 つを暗くする。PAL では赤と緑が入れ替わるが、入れ替えは入れていない。
- 強調は $xE と $xF の列には効かない。$xD の列には効く。白黒とは別々に掛かる。

仕様に無い値:

- 暗くする割合 `DimOnce = 220`・`DimTwice = 190`（256 分の 1 単位）。wiki に RGB での割合は無い。NTSC_video の「弱めると電圧が平均 0.816328 倍になる」と、白 1.100 V・黒 0.312 V から、3 bit とも立てたときの白が (0.816 × 1.100 − 0.312) ÷ (1.100 − 0.312) ≒ 0.74 倍になるように決めた。1 bit はその平方根。実物は信号の位相ごとに弱めるので、色合いは近似になる。
- 効くまでの遅れ `TintDelay = 2`。wiki に白黒と強調の遅れは無い。`nmi_sync` の `demo_ntsc` の readme は、書き込みが y=121 の x=80 と x=81 に 1 コマおきに来ると書く。この位置になる値が 2 だった。

確かめる試験 ROM: blargg の `nmi_sync/demo_ntsc.nes`。

## 行の途中の書き込み（`Bus/Bus.fs`、`Ppu/Ppu.fs`、`Ppu/PpuState.fs`）

出典: https://www.nesdev.org/wiki/PPU_registers （Rendering control）

- 行の途中で `$2001` の表示の bit を変えると、書いた位置から右だけが変わる。消した層は透明として扱い、もう片方が有効なら背景の読み込みは続く。
- 背景の絵の表（`$2000` の bit4）と、`$2005`・`$2006` の 1 回目は、書く前に読み終えるタイルまでを先に読む。タイルの絵は 8 ドットの 5 ドット目から読むので（https://www.nesdev.org/wiki/PPU_rendering ）、`$2000` はそこまでを読み終えたと数える（`PatternLeadPixels`）。横の位置は、その行で最初に読むときの T から取る。

- `$2005` の 1 回目の下 3 bit（細かい横の位置）は、書いた位置から右にだけ効く（https://www.nesdev.org/wiki/PPU_scrolling ）。上 5 bit は次の行から効く。

仕様に無い値と、入れていないもの:

- 細かい横の位置が効くまでの遅れ `FineXDelay = 2`。wiki にドット数は無い。`TintDelay` に合わせた。
- 表示が変わるまでの遅れ `LayerDelay = 3`。wiki は「書き込みのおよそ 3〜4 ドットあと」と書く。`TintDelay` で合わせた位置から 3 ドット右にした。
- 実機は横の位置をドット 257 で写す。ここでは次の行の最初の読み込みで写すので、ドット 257 より後ろの `$2005` が 1 行早く効く。

確かめる試験 ROM: `scanline/scanline.nes` と `scrolltest/scroll.nes`。`scanline` の書き込みの位置はコマによって 13 ドット散り、どのコマでも合う位置は無い。4 コマに 1 コマ、1 段目の星の左端が 1〜3 ドット残り、別の 1 コマで 2 段目の縦線が欠ける。実機でも同じになるかは確かめていない。

## 行の途中で描画を切ったときの OAM の化け（`Ppu/PpuSprites.fs` の `keepSmear`・`smearOam`）

出典: https://github.com/100thCoin/AccuracyCoin （`OAM Corruption` の注釈）

- 見える行の途中で描画を切ると、次に描画が有効になった行で、OAM の 1 行（8 バイト）が 0 行の写しになる。どの行かは、切った瞬間の、選んだ体の置き場の番地で決まる。
- スプライトの絵を読むドット 257〜320 では、置き場の番地は「PPU のレジスタ」の節に書いた `$2004` の読みと同じ順に進む。1 体に 8 ドットで、Y、絵の番号、属性、X を 5 回。そこで番地は、8 ドットごとに 4 進み、8 ドットの中では 3 で止まる（`fetchSteps`）。

仕様に無い値と、近似:

- 垂直帰線のあいだに描画を戻したときは、プリレンダー行のドット 260 で化けさせる。

## 描画中の `$2006` と `$2007`（`Ppu/PpuBackground.fs`、`Ppu/PpuFetch.fs`）

出典: https://github.com/100thCoin/AccuracyCoin （`Hybrid Addresses`・`$2007 Stress Test`・`ALE + Read` の注釈）

- PPU は 1 バイトを 2 ドットで読む。1 ドット目で番地を出し、2 ドット目で値を読む。
- `$2006` の 2 回目がネームテーブルの番地を出すドットで効くと、そのタイルの番号だけ、番地の下 8 ビットが前のまま残る。効くのは書いたドットの 4 ドットあと（`AddressDelay`）。
- 描画中に `$2007` を読むと、V の番地の値ではなく、PPU がそのとき読んでいる値がバッファに入る。入るのは、CPU が読むサイクルの頭から 6 ドットあと（`BufferDelay`）。
- `$2007` の読みが番地を出すドットに当たると、番地の下 8 ビットは直前に読んだ値になる。背景の絵の番なら、そのタイルの絵も同じ値になる。

仕様に無い値と、近似:

- 実機では CPU と PPU の時計の合い方で、効くドットが 1 つ変わる。ここでは片方に決めている。
- 実機で値が決まらないドットでは、混ざった番地で 1 回だけ読んだ値にする。
- 番号と属性の番、スプライトの絵、次の行の頭の 2 枚、MMC5 の拡張の絵では、`$2007` の読みが当たっても画面の絵を変えない。

## 描画を止めたときの背景のシフトレジスタ（`Ppu/PpuBackground.fs` の `holdShift`・`resumeShift`）

出典: https://www.nesdev.org/wiki/PPU_rendering 、https://www.nesdev.org/wiki/PPU_signals 、https://github.com/100thCoin/AccuracyCoin （`Rendering Flag Behavior` と `BG Serial In` の注釈）

- 背景とスプライトのどちらかが有効なら、背景のシフトレジスタは 1 ドットに 1 つ進み、8 ドットごとに次のタイルが入る。両方とも無効のあいだは止まり、中身が残る。止まることは AccuracyCoin の注釈による。wiki の PPU_signals の表にも、描画の信号は止めているあいだ無効とある。
- 次のタイルが入らないまま進むと、右から 0（下の面）と 1（上の面）が入る。色の番号では 2 になる（`SerialIn`）。PPU_rendering の Notes。
- 止めた位置から 16 ドット分の中身を `BgHeld` に取り、描画を戻した位置から貼る。

仕様に無い値と、入れていないもの:

- `$2001` を書いてから止まる・動き出すまでの遅れ `ShiftDelay = 2`。wiki のドットの数え方（1 つ目のシフトがドット 2）に直すと 4 ドットの遅れになる。wiki は「およそ 3〜4 ドットあと」、AccuracyCoin の注釈は「2〜5 ドットで、PPU の版と位相で変わる」と書く。3 ドットでは `BG Serial In` が通らないので 4 にした。
- 右から入った分の属性は、最後に読んだタイルのものを続ける。wiki に文での説明は無い。
- 行末のドット 321〜336 の途中で止めた・戻したときに、V の横の位置がどこまで進むかは入れていない。
- 描画を戻した位置がドット 254 より後ろなら、その行には貼らない。次の行は頭のタイルを読み直したものになる。

確かめる試験 ROM: AccuracyCoin。`BG Serial In` は書き込みの位置が 1 ドットずれても落ちる。

## 描画を止めたときのスプライトのシフトレジスタ（`Ppu/PpuSprites.fs` の `holdShift`・`resumeShift`）

出典: https://github.com/100thCoin/AccuracyCoin （`Stale Sprite Shift Regs` と `Stale BG Shift Registers` の注釈）

- 8 体それぞれが X の数えと絵を持ち、「数えている」か「描いている」かのどちらかにある。描画を止めているあいだ、絵は止まり、X の数えは進む。数え終わった体は、描画を戻したドットから出る。
- X と絵は、描画が有効なドット 257〜320 で読み直す（1 体に 8 ドット）。
- ドット 339 で描画が有効なら「数えている」に変わる。無効なら前の行の終わりの「描いている」のままなので、X に関係なく、描画を戻したドットから出る。
- 止まる・動き出すまでの遅れは、背景と同じ `ShiftDelay`。

入れていないもの:

- 垂直帰線で止めたときに残る絵は、止めたときの OAM から作る。実機で残るのは、ライン 239 の終わりに読んだ絵。
- 読み直しの途中で止めた体は、読み終えたか読んでいないかのどちらかに寄せる。

確かめる試験 ROM: AccuracyCoin。

## 次の行のために選んだ 8 体（`Ppu/PpuSprites.fs` の `pickFor`・`pickAtDot`・`fetchPicked`・`resizeFetch`）

出典: https://www.nesdev.org/wiki/PPU_sprite_evaluation 、https://github.com/100thCoin/AccuracyCoin （`Suddenly Resize Sprite` と `Sprites On Scanline 0` の注釈）、https://forums.nesdev.org/viewtopic.php?t=26291

- ドット 1〜64 で 8 体分の置き場を `$FF` で消し、65〜256 で次の行に出る体を選んで写す。範囲の外の体は 2 ドット、中の体は 8 ドットかかる。
- 描画を止めると、置き場はそのまま残る。ドット 65 より後ろで戻すと、次の行はその 8 体を読む。
- 絵はドット 257〜320 で読む（1 体に 8 ドット）。どの行を読むかと、範囲に入っているかは、このときの行と `$2000` の大きさで決まる。範囲の外なら絵は出ない。
- プリレンダーラインの行番号は 261 & 255 = 5 として扱う。
- ライン 0 の前の 1 ドットを飛ばすコマでは、初めの 1 点が X = 0 に出て、残りの 7 点が 1 ドット左にずれる（コンポジットの PPU）。

入れていないもの:

- 戻した行の残りのドットで、選ぶ作業が途中から続く動き（AccuracyCoin の `Frozen OAM2 Increment`）。
- 選んでいる途中で大きさを変えたときの、体ごとの高さの違い。
- 垂直帰線で止めたときは、ライン 239 で選ばれる体を、止めたときの OAM から作る。
- 取っておいた体で描く行では、スプライトの絵の読み込みで MMC2・MMC4 の絵の切り替えが動かない。

## 描画を止めているあいだの背景色（`Ppu/PpuBackdrop.fs`）

出典: https://www.nesdev.org/wiki/PPU_palettes （Backdrop override）、https://www.nesdev.org/wiki/Full_palette_demo

- 背景とスプライトの両方が無効のとき、V が $3F00〜$3FFF を指すと、背景色の代わりにその番地の色が出る。
- `$2006` の 2 回目の書き込みと、`$2007` の読み書きで V が動くと、その行の途中から色が変わる。

仕様に無い値と、入れていないもの:

- 効くまでの遅れ `Delay = 2`。wiki にドット数は無い。白黒と強調の `TintDelay` に合わせた。`full_palette` の格子は列の真ん中で比べるので、この値の正しさまでは確かめられない。
- `$2007` に書いた色そのものが約 1 ドットだけ出る動き（Full_palette_demo）は入れていない。

確かめる試験 ROM: blargg の `full_palette/full_palette.nes`・`full_palette/full_palette_smooth.nes`。

## 非公式命令 $8B（ANE / XAA、`Cpu/Execute.fs`）

出典: https://www.nesdev.org/wiki/Visual6502wiki/6502_Opcode_8B_(XAA,_ANE)

- 結果は A = (A | magic) & X & imm。N と Z をこの結果で立てる。
- wiki は、結果がチップの型・製造のばらつき・電源・温度で変わると書いている（https://www.nesdev.org/wiki/Programming_with_unofficial_opcodes も「アナログの影響で予測できない」と書く）。

仕様に無い値:

- magic = $EE。wiki の表に 2A03 の行は無い。表で「安定」とされた MOS 6502（8402）と 6502B（8207）の値を採った。

## DMA（`Bus/Bus.fs`、`Apu/DmcChannel.fs`、`Apu/DmcDma.fs`）

出典: https://www.nesdev.org/wiki/DMA

- CPU を止められるのは読むサイクルだけ。書いているサイクルでは DMC の DMA を走らせず、次のサイクルに回す（「DMA can only halt on CPU read cycles.」）。
- `$4015` で始めた最初の load の DMA は、書き込みから 2 つ目の APU サイクルの get で止める。CPU サイクルでは 3 つ目か 4 つ目になるので、書き込みの偶奇で待ちを 3 / 4 にする（`DmaDelay`）。
- DMC の DMA は、止めたのが get なら 3、そうでなければ揃えの 1 を足して 4 サイクル（`DmcDma.totalCycles`）。
- OAM DMA は、止めたあと必要なら揃えを 1 サイクル入れてから get と put を 256 回。513 か 514 サイクル。
- `INC $4014` のように 2 サイクル続けて書く命令では、1 回目の書き込みで OAM DMA を始めない。止められるのは読むサイクルだけなので、2 回目のあとに 1 回だけ走り、ページは 2 回目の値になる。
- OAM DMA の途中に DMC の DMA が来たときは 2 サイクル。最後から 2 番目の put で来たら 1、最後の put で来たら OAM DMA の後ろに 3 サイクル延びる。

確かめる試験 ROM: AccuracyCoin の `INC $4014`、blargg の `sprdma_and_dmc_dma`（`sprdma_and_dmc_dma.nes`、`sprdma_and_dmc_dma_512.nes`）と `dmc_dma_during_read4/dma_4016_read.nes`。入手元は `.github/scripts/ci/test-roms.fs`。

## `$2007` を続けて読む（`Ppu/PpuRegisters.fs`）

出典: https://www.nesdev.org/wiki/DMA の「Register conflicts」（「$2007 reads on adjacent cycles may have unexpected behavior.」）と、blargg の `dmc_dma_during_read4/source/double_2007_read.s`（「Double read of $2007 sometimes ignores extra read」）。

- `$2007` を読んだすぐあとの `$2007` の読み出しは無視する。無視した読み出しは直前に返した値（open bus）を返し、アドレスも読み出しバッファも動かさない。
- 時刻は `DataReadStamp`（フレーム × 89342 ＋ ライン × 341 ＋ ドット）に持ち、差で判定する。

仕様に無い値:

- 無視する幅 6 ドット（`DataReadIgnoreDots`）。wiki にも試験の説明にも幅の数は無い。1 CPU サイクルは 3 ドットなので、2 サイクル続けて読んだときだけ当たる幅にした。`double_2007_read` の出力は CPU と PPU の位相で 4 通りの CRC のどれかになると試験のソースが書いている。ROM の試験は、`double_2007_read` がその 4 通りのどれかになることと、`dma_2007_read` が試験のソースに書かれた 2 通りのどれかになることを見ている。

## 命令の表とサイクル数（`Cpu/OpcodeTable.fs`）

出典: https://www.nesdev.org/wiki/Instruction_reference 、https://www.nesdev.org/wiki/6502_cycle_times

- 公式命令の opcode・番地の求め方・基本のサイクル数。たとえば LDA abs,X は 4（ページをまたぐと 5）、STA abs,X は 5、STA (d),Y は 6、ASL / INC abs,X は 7、JMP abs は 3、JMP (a) は 5、JSR・RTS・RTI は 6、PHA・PHP は 3、PLA・PLP は 4、BRK は 7。
- 読む命令の abs,X・abs,Y・(d),Y は、ページをまたいだら 1 足す（6502_cycle_times の「+」）。表の `e` がこれ。
- 書く命令と RMW の添字付きは、またいでもまたがなくてもサイクル数が同じ（表に「+」が無い）。表の `ew` がこれ。
- 分岐は 2。飛ぶと 1 足し、ページをまたぐとさらに 1 足す（`Execute.branch`）。

## 番地の求め方（`Cpu/Addressing.fs`、`Cpu/Cpu.fs`、`Cpu/Instruction.fs`、`Cpu/Disassembler.fs`）

出典: https://www.nesdev.org/wiki/CPU_addressing_modes 、https://www.nesdev.org/wiki/Instruction_reference

- d,X と d,Y は (arg + 添字) % 256。ゼロページの中で回る。
- (d,X) はポインタの下位・上位とも (arg + X) % 256 と (arg + X + 1) % 256 から読む。(d),Y の上位は (arg + 1) % 256 から読む。
- 分岐のオフセットは 8 bit の符号付きで、分岐命令の直後の命令の番地（PC + 2）が起点。逆アセンブラも PC + 2 にオフセットを足して飛び先を出す（`Disassembler` の `Relative`）。
- オペランドのバイト数は番地の求め方で決まる（`Instruction.operandSize`）。
- JMP (a) は、ポインタの番地の下位が $FF のとき、上位を同じページの頭から読む（JMP ($03FF) は $03FF と $0300 を読む）。`readWordWithBug`。
- 書く命令の添字付きは、まず上位の繰り上がりを足す前の番地を読み、それから正しい番地へ書く（「the CPU first reads from the partially added address」）。`Cpu.dummyReadAddr` はこの番地を作る。

仕様に無い値:

- 読む命令でページをまたいだときに、繰り上がり前の番地を空読みすること（`ReadCross`）、RMW の添字付きでも空読みすること（`AlwaysIndexed` を RMW にも使う）。開いたページは書く命令についてだけ書いている。

### 空読み（`Cpu.executeTable`、`Execute.branch`・`jsr`・`returnFetch`）

出典: 試験 ROM の `cpu_exec_space` の readme と、AccuracyCoin（https://github.com/100thCoin/AccuracyCoin）の README の Implied Dummy Reads・Branch Dummy Reads・JSR Edge Cases

- 1 バイトの命令は、2 サイクル目に次の番地を読んで捨てる。BRK も同じで、詰め物のバイトを読む。
- 飛ぶ分岐は、3 サイクル目に次の命令の番地を読む。ページをまたぐと、4 サイクル目に上位を直す前の番地を読む。
- JSR は、下位のバイト、スタックの空読み、戻り先を積む、上位のバイト、の順に読み書きする。積んだ値が上位のバイトを上書きすると、飛び先が変わる。
- RTS は、6 サイクル目に戻り先の 1 つ前の番地を読む。
- (d,X) は、3 サイクル目に X を足す前のゼロページを読む。中身を読むのは 6 サイクル目になる。

読んで何かが変わるのは `$2000-$5FFF` だけなので（`Bus.isIo`）、RAM と PRG ROM の空読みは省く。サイクル数は省いても同じ。PC が `$1FFE-$5FFF` の命令だけ、速い道を使わず表の道で動かす（`Cpu.nearIo`）。

## 演算とフラグ（`Cpu/Execute.fs`、`Cpu/CpuState.fs`）

出典: https://www.nesdev.org/wiki/Instruction_reference 、https://www.nesdev.org/wiki/Status_flags 、https://www.nesdev.org/wiki/CPU

- P の並びは上から N V 1 B D I Z C（`StatusFlags`）。
- ADC の V は (result ^ A) & (result ^ memory) & $80。SBC はメモリの値を反転して ADC と同じ式で足す。
- CMP・CPX・CPY は、レジスタ ≥ メモリで C、等しいと Z、差の bit7 で N。V は変えない。
- D フラグは立てたり下ろしたりできるが、演算には効かない（2A03 は 6502 の 10 進モードを持たない）。ADC と SBC は D を見ない。
- PHP は B と bit5 を 1 にして積む。PLP と RTI は、取り出した値の B と bit5 を使わない（この実装は B を 0、bit5 を 1 にしておく）。
- JSR は「次の命令の 1 バイト前」を積み、RTS は取り出した番地に 1 を足す。

## 非公式命令（`Cpu/OpcodeTable.fs`、`Cpu/Execute.fs`）

出典: https://www.nesdev.org/wiki/Programming_with_unofficial_opcodes 、https://www.nesdev.org/wiki/CPU_unofficial_opcodes

- ALR（$4B）は AND #i のあと LSR A。ANC（$0B、$2B）は AND #i のあと bit7 を C に写す。
- ARR（$6B）は AND #i のあと ROR A に近いが、C は bit6、V は bit6 xor bit5。
- AXS（$CB）は X = (A AND X) − #i（借りを入れない）で、N・Z・C を立てる。
- LAX は LDA のあと TAX。SAX は A AND X を書き、フラグは変えない。opcode とサイクル数はページの表のとおり（(d),Y と a,Y はまたぐと 1 足す）。
- DCP・ISC・RLA・RRA・SLO・SRE は、それぞれ DEC+CMP、INC+SBC、ROL+AND、ROR+ADC、ASL+ORA、LSR+EOR。7 つの番地の形の opcode と、サイクル数 (d,X) 8・d 5・a 6・(d),Y 8・d,X 6・a,Y 7・a,X 7。
- $EB は $E9 と同じ SBC #i。
- 1 バイトの NOP（$1A、$3A、$5A、$7A、$DA、$FA）は 2 サイクルでメモリを読まない。$80・$82・$89・$C2・$E2 は即値を読んで飛ばす。$04・$44・$64（3）、$14・$34・$54・$74・$D4・$F4（4）、$0C（4）、$1C・$3C・$5C・$7C・$DC・$FC（4 か 5）はメモリを読んで捨てる（`nopRead`）。
- SHY（$9C、a,X）と SHX（$9E、a,Y）は 5 サイクルで、書く値は「書いた番地の上位バイト + 1」と AND をとる。
- ページの表の名前は ISC と AHX。この実装は ISB と SHA の名前で出す。

仕様に無い値:

- $AB（`atx`）は A と X に即値をそのまま入れる。ページは、LAX の即値の形は「データバスの雑音の影響を受ける」とだけ書く。
- SHA（$93、$9F）・TAS（$9B）・LAS（$BB）の中身と、SH 系の命令でページをまたいだときに書く番地の上位が値と AND になること。開いたページは名前と opcode しか書いていない。
- CPU を止める opcode（ページでは STP）は表に入れず、`InvalidOpcode` で止める。

## 割り込み（`Cpu/Interrupt.fs`、`Cpu/Cpu.fs`、`Bus/CpuPpuSync.fs`）

出典: https://www.nesdev.org/wiki/CPU_interrupts 、https://www.nesdev.org/wiki/Status_flags 、https://www.nesdev.org/wiki/Instruction_reference

- ベクタは NMI が $FFFA、リセットが $FFFC、IRQ と BRK が $FFFE。
- IRQ と NMI の手順は 7 サイクル。PC の上位・下位を積み、P を積み、ベクタの 2 バイトを読む（`NmiCycles`・`IrqCycles`、`Interrupt.service`）。
- 積む P の B は、BRK と PHP で 1、IRQ と NMI で 0。BRK は PC + 2 を積み、I を立てる。
- CLI・SEI・PLP は I を変える前に割り込みを見るので、効き目が 1 命令遅れる（`Cpu.keepPolledMask` の `IrqDelay` と `IrqBypassMask`）。RTI で I が下りたときは、RTI のすぐあとに IRQ に入る。
- 割り込みを見るのはほとんどの命令で最後のサイクルで、見ているのは最後から 2 つ目のサイクルの終わりの線の状態。各サイクルの前に PPU と MMC3 の線は `LastNmi`・`LastIrq`、APU は `LastApuIrq`、CPU のサイクルで数えるマッパーと MMC5・TC0690（マッパー 48）の IRQ は `LastMapperIrq` に残し、命令の後で残した値を見る（`Bus.irqPolled`、`NesMachine.pollInterrupts`）。
- 7 サイクルの頭の 2 サイクルは、IRQ と NMI では同じ番地の空読み。BRK では opcode と詰め物のバイトを読む。
- BRK か IRQ の手順の途中で NMI が来ると、積む P はそのままで、行き先だけが $FFFA に変わる（`Bus.takeNmiVector`）。
- 割り込みの手順は割り込みを見ないので、ハンドラの 1 命令目は必ず動く。
- ページをまたがずに飛ぶ分岐（3 サイクル）は、最後のサイクルで割り込みを見ない。そのサイクルで初めて見えた割り込みは、次の命令のあとに入る（`FreshNmi`・`FreshIrq`）。
- ページをまたいで飛ぶ分岐（4 サイクル）では、3 サイクル目の前に見えていた APU の割り込みは、3 サイクル目の空読みが `$4015` に当たって旗を下ろしても残る（`Execute.branch`、`Bus.holdIrqLine`）。出典は AccuracyCoin（https://github.com/100thCoin/AccuracyCoin）の Interrupt Flag Latency の最後の段。
- `$4014` を書く命令は、OAM DMA の前の線を見る。DMA の間に来た割り込みは、次の命令のあとに入る（`Bus.oamDma`）。出典は `cpu_interrupts_v2` の `4-irq_and_dma` の表。

wiki に書かれていない読み方:

- MMC3 の線は、描画の読み込みで立っても、`$2006`・`$2007` で A12 が動いて立っても、`$E000` で下りても、動いたサイクルの次のサイクルの前に `LastIrq` へ残す。線が動いてから CPU に届くまでの時間は、MMC3 のページにも PPU_scrolling のページにも無い。

## 電源投入とリセット（`Cpu/CpuState.fs`、`Cpu/Interrupt.fs`、`Emulator/NesMachine.fs`）

出典: https://www.nesdev.org/wiki/CPU_power_up_state

- 電源投入: A・X・Y は 0、S は $FD、I は 1、C・Z・D・V・N は 0、PC は ($FFFC)（`CpuState.create`、`Interrupt.reset`）。
- リセット: S を 3 減らし、I を立て、PC は ($FFFC)。A・X・Y と I 以外のフラグは変えない（`Interrupt.softReset`）。
- 内蔵 RAM はリセットで変えない（`NesMachine.softReset` は RAM を消さない）。

仕様に無い値:

- 電源投入の RAM を 0 で埋める（`Bus.create`）。ページは「電源投入では当てにならない」と書く。
- リセットの手順を 7 サイクルとすること（`ResetCycles`）。開いたページにリセットのサイクル数は無い。

## CPU のメモリマップと open bus（`Bus/Bus.fs`）

出典: https://www.nesdev.org/wiki/CPU_memory_map 、https://www.nesdev.org/wiki/Open_bus_behavior

- $0000-$07FF が 2 KB の内蔵 RAM で、$0800-$1FFF はその写し（`a &&& 0x7FF`）。
- $2000-$2007 が PPU のレジスタで、$2008-$3FFF は 8 バイトごとの写し（`a &&& 0x0007`）。
- $4000-$4017 が APU と入出力。$4020-$FFFF はカートリッジが使う。
- open bus は直前にバスに乗った値（`DataBus`）。$4000-$4014 と $4018-$7FFF のうち、カートリッジが答えない番地を読むと返る。絶対番地の命令ではオペランドの最後のバイト（番地の上位）、添字付き・間接の命令では添字を足す前の上位になる。
- WRAM の無いカートリッジの $6000-$7FFF も同じ値を返す。
- $4016・$4017 は、読んだ値の bit 7-5 が open bus。
- $4015 は CPU の中のレジスタなので、読んでも `DataBus` は変わらない。bit 5 は open bus。出典は https://www.nesdev.org/wiki/APU の「Status ($4015)」。
- DMC の DMA が読んだ値もバスに残る。
- PPU のレジスタは、書き込みが PPU の I/O バスに値を残す。書き込み専用のレジスタを読むと、その値が返る（`readPpuRegister` の `state.Ppu.OpenBus`、`$2002` への書き込み）。

仕様に無い値:

- 書き込みと OAM DMA でも、最後に流れた値が `DataBus` に残ること。ページは読み出しのことしか書いていない。
- MMC5 の読めないレジスタは 0、ExRAM を読めないモードの $5C00-$5FFF は 0xFF を返すこと。open bus にはしていない。

## コントローラの口（`Bus/Bus.fs`）

出典: https://www.nesdev.org/wiki/Standard_controller 、https://www.nesdev.org/wiki/Open_bus_behavior

- `$4016` への書き込みは 2 つのコントローラを同時にラッチする。1 つ目は `$4016`、2 つ目は `$4017` で読む。
- コントローラの口が出すのは bit4-0 だけ。bit7-5 は前の値のままで、ふつうは番地の上位 $40 の 010。`openBusHigh` は `(addr >>> 8) &&& 0xE0` で $40 を返し、下位は `&&& 0x1F` で切る。Paperboy は $40 か $41 でないと動かない。

## DMC DMA と読み出しの重なり（`Bus/Bus.fs`、`Apu/DmcDma.fs`）

上の「DMA」の節の続き。

出典: https://www.nesdev.org/wiki/DMA の「Register conflicts」

- CPU が止まっているあいだ、DMA の何もしないサイクル（halt・dummy・揃え）では、止まった読み出しを繰り返す。
- `$2002` や `$2007` は、DMC の DMA と重なると 2 回以上余分に読まれる。`$2007` の例は 3 回。`runDmcDma` は PPU のレジスタを、get の前まで繰り返して読む（3 サイクルなら 2 回、4 サイクルなら 3 回）。
- `$4015` も同じように繰り返して読むので、本物の読みの前にフレームの割り込みの旗が下りる（`repeatHaltedRead`）。
- DMA で止まる場所が合うように、値を捨てるサイクルも命令の途中の本来の位置で進める（`Bus.passCycle`）。JSR の 3、RTS・RTI・PLA・PLP の 2 と 3、PHA・PHP の 2、`zp,X`・`zp,Y` の 3 サイクル目。
- NES-001 と AV ファミコンでは、コントローラは続けて読まれた分を 1 回と数える。
- レジスタは、CPU が止まっている番地の上 11 ビットと、DMA の番地の下 5 ビットで選ばれる。CPU が `$4000`〜`$401F` で止まっていると、DMA がサンプルを取るサイクルに `$4015`・`$4016`・`$4017` も読まれることがある（`DmcDma.conflict`、`readConflict`）。
- `$4015` が選ばれると、チップの中では `$4015` の値が見え、バスに出ているサンプルの値は使われない。DMC にも `$4015` の値が渡る。
- `$4016`・`$4017` が選ばれると、サンプルの値とコントローラの値がバスの上でぶつかる。CPU が止まっている番地と同じコントローラなら、続けて読まれた分に入るので、余分には数えない。
- `$4015` で音を止めた書き込みから、出力がバッファを空けるまでのサイクル数で、DMA の動きが変わる。1 なら全部の DMA、2 と 3 なら 1 サイクルだけ止まってやめる、4 以上なら起きない。空いたあとで止めた DMA は最後まで走る（`DmcChannel` の `StopPlan` と `LateDma`）。
- ループなしの 1 バイトの音は、取ったサイクルから 3 サイクル目にバッファが空くと、1 サイクルだけ止まってやめる。
- 1 サイクルの DMA は、書き込みのサイクルに当たると遅れずに消える。

仕様に無い値:

- `$4016`・`$4017` とぶつかった値は、上の 3 ビットをサンプルから、下の 5 ビットをコントローラから取る。AccuracyCoin の `DMC DMA Bus Conflicts` の注釈による。この値を DMC にも渡す（ページは「壊れる」とだけ書き、AccuracyCoin は確かめていない）。
- `$4015` とぶつかったとき、外のバスにはサンプルの値が残ること。フレームの割り込みの旗は、ふつうの読みと同じに下ろす。どちらも AccuracyCoin の同じ試験が見る。
- 止めた直後の DMA のサイクル数は、AccuracyCoin の `Explicit DMA Abort` と `Implicit DMA Abort` の答えの表に合わせた。1 バイトの音のほうは答えが 2 通りあり、1990 年より前の CPU の表を選んだ（あとの CPU では、取った次のサイクルにバッファが空くと DMA がもう 1 回起きる）。
- DMA が取った次のサイクルに出力がバッファを見たときは、まだ空として扱い、8 ビットぶん無音にしてバイトを残すこと。ページには書かれていない。`Implicit DMA Abort` の 4 番の表（この場面で 2 回目の DMA が起きない）から決めた。
- OAM DMA の途中に 1 サイクルの DMA が来ても、長さを変えないこと。
- コントローラの余分な読みを 1 回にすること（`DmcDma.ExtraReads = 1`）。ページは CPU の読み出しが「1 回か 3 回余分」と書き、続けて読んだ分は 1 回と数えると書く。間に DMA の get（別の番地）が挟まって 2 回に分かれる、という読み方でこの数にした。RF ファミコン（読み出しのたびに数える）には合わせていない。

## RMW の 2 回書き（`Cpu/Execute.fs`、`Bus/Bus.fs`）

出典: https://www.nesdev.org/wiki/Instruction_reference 、https://www.nesdev.org/wiki/MMC1

- ASL・LSR・ROL・ROR・INC・DEC は、元の値を一度書き戻してから新しい値を書く（`rmwRead`）。非公式の RMW 命令も同じ関数を通る。
- MMC1 のシリアルポートは、続けて書かれた 2 回目以降を捨てる。Bill & Ted は INC でリセットしたあとの次のサイクルの書き込みが捨てられることを当てにしている。$8000 以上への RMW では `Bus.markRmwDummyWrite` でマッパーに知らせる。

## ゲームジーニー（`Bus/Cheats.fs`）

出典: https://www.nesdev.org/wiki/Game_Genie 、同じページの External links にある https://www.nesdev.org/nesgg.txt （「NES Game Genie Code Format DOC v0.71」、Benzene of Digital Emutations、1997-07-10）

- 置き換えるのは CPU の $8000-$FFFF。比べる値があるコードは、元のバイトがその値と等しいときだけ置き換える（`CheatTable.Apply`）。
- 文字と 4 bit の値の表（A P Z L G I T Y E O X U K S V N が 0〜F）と、6 文字・8 文字のコードから番地・値・比べる値への bit の並べ方は nesgg.txt の表のとおり。番地は 15 bit に $8000 を足す。

仕様に無い値:

- コードの長さは 3 文字目の bit3 でなく、文字数で見分ける。nesgg.txt はどちらの値がどちらの長さかを書いていない。
- 本物は 3 つまで。この実装は数を限らない。`番地:値` の形（`decodeRaw`）はゲームジーニーではなく、この実装の書き方で、$8000 未満にも使える。

## NSF の再生（`Emulator/NsfPlayer.fs`）

出典: https://www.nesdev.org/wiki/NSF 、https://www.nesdev.org/wiki/Cycle_reference_chart

- INIT の前に、$0000-$07FF と $6000-$7FFF を 0 で埋め、$4000-$4013 に $00、$4017 に $40 を書き、バンク切り替えの曲なら $070-$077 の値を $5FF8-$5FFF に書く。
- A は曲番号から 1 を引いた値（ヘッダの $007 は 1 から数える）、X は NTSC で 0。
- INIT は RTS で終わる。PLAY はヘッダの $06E-$06F（NTSC、1/1000000 秒単位）の間隔で呼ぶ（`playPeriod`）。
- CPU のクロック 1.789773 MHz（`CpuHz`）と、NTSC のフレームレート 60.0988 Hz（`FrameCycles`）。

仕様に無い値:

- 呼んだルーチンの戻り先 `ReturnPc = $4100`、1 回の呼び出しの上限 1 秒分（`CallBudgetCycles`）、INIT の前の S = $FD と P = $24、パレット $3F00 に $0F を書くこと。

## ROM を読み込むとき（`Emulator/NesMachine.fs`）

出典: https://www.nesdev.org/wiki/NES_2.0 、https://www.nesdev.org/wiki/INES 、https://www.nesdev.org/wiki/CPROM

- NES 2.0 の byte 15 で周辺機器をつなぐ。値と機器は下の「NES 2.0 のヘッダ」の節。
- バッテリセーブは、ふつうは iNES の Flags 6 bit1（$6000-$7FFF のバッテリ付き PRG RAM）があるときだけ PRG RAM を取り出す・戻す（`trySaveBattery`、`tryLoadBattery`）。
- 例外は Bandai のマッパーで、Flags 6 を見る前に処理する。LZ93D50 の SRAM 版は PRG RAM を、ほかは EEPROM の中身を取り出す・戻す（上の「Bandai の EEPROM」の節）。
- mapper 13（CPROM）の CHR RAM は 16 KB。

## OAM の表示（`Emulator/OamView.fs`）

出典: https://www.nesdev.org/wiki/PPU_OAM

- OAM は 64 個 × 4 バイト。並びは Y、タイル、属性、X。
- スプライトは 1 ライン遅れて出るので、表示の Y は OAM の値 + 1。

## nestest（`Emulator/NesMachine.fs`）

出典: https://www.nesdev.org/wiki/Emulator_tests

- nestest は $C000 から走らせて、正しいログと比べる（`enterNestestAutoMode`）。

## PPU のレジスタ（`Ppu/PpuRegisters.fs`、`Ppu/PpuState.fs`）

出典: https://www.nesdev.org/wiki/PPU_registers

- `$2000` の bit0-1 が基本のネームテーブル、bit2 が `$2007` で進む幅（0 で 1、1 で 32）、bit3 が 8x8 のスプライトのパターンテーブル、bit4 が背景のパターンテーブル、bit5 がスプライトの大きさ（0 で 8x8、1 で 8x16）、bit7 が VBlank の NMI。`PpuState` の `NmiEnable` `CtrlSpriteSize` `CtrlBgPattern` `CtrlSpritePattern` `VramIncStep` はこの bit。
- `$2001` の bit1 が左端 8 ドットの背景、bit2 が左端 8 ドットのスプライト（0 で隠す）、bit3 が背景、bit4 がスプライトの表示。`MaskBgLeftClip` `MaskSprLeftClip` `MaskBgEnable` `MaskSprEnable` はこの bit。
- `$2002` の bit7 が VBlank、bit6 がスプライト 0 ヒット、bit5 がスプライトのあふれ。読むと VBlank の bit を落とし、w を 0 に戻す（`readStatusAt`）。
- `$2003` で OAM の番地を決め、`$2004` の書き込みはその番地に書いて番地を 1 進める。読み出しは番地を進めない（「Writes will increment OAMADDR after the write; reads do not.」）。
- 見える行とプリレンダー行のドット 257〜320 では、OAMADDR が 0 に戻る（同じページの「Values during rendering」、`clearOamAddrInFetch`）。ページは描画が有効なことを条件に挙げていないが、スプライトのタイルを読む区間の動きなので、背景かスプライトが有効なときだけ戻す。
- 描画中（背景かスプライトが有効なときの、見える行とプリレンダー行）の `$2004` への書き込みは、OAM を変えず、OAMADDR を (OAMADDR + 4) & $FC に進める（`writeOamData`）。OAM DMA の書き込みも同じ。出典は同じページと、AccuracyCoin の `Address $2004 behavior` の注釈。
- 描画中の見える行で `$2004` を読むと、OAM の番地の中身ではなく、PPU がそのドットで扱っている値が読める（`PpuSprites.oamOnBus`）。出典は AccuracyCoin の `$2004 Stress Test` の注釈。
  - ドット 1〜64 は `$FF`。65〜256 は選んでいる最中の値で、奇数ドットは OAM、偶数ドットは 8 体の置き場に書いた値。置き場がいっぱいか、OAM の終わりまで見たあとは、偶数ドットで置き場の値が読める。
  - 257〜320 は 1 体に 8 ドットで、Y、絵の番号、属性、X を 5 回。321〜340 と次の行のドット 0 は、置き場の 0 番。
  - 8 体そろったあと、Y が範囲の外なら番地は体の番号と下の 2 bit が別々に 1 ずつ進む（繰り上がらない）。
  - 入れていないもの: プリレンダー行での読み（OAM の番地の中身を返す）、行の途中で描画を切って戻したときの置き場の残り。
- 描画中の見える行でスプライトを選び始める番地は、ドット 65 の OAMADDR（`PpuSprites.startOf`）。ふだんは 0。出典は AccuracyCoin の `Arbitrary Sprite zero` と `Misaligned OAM behavior` の注釈。
  - 最初に見た体が行の範囲に入っていれば、それが 0 番になる（OAM の先頭の体とは限らない）。始まりより前の体は、その行では選ばない。
  - 番地が 4 の倍数でないときは、ずれたまま 4 バイトを 1 体として読む。Y が範囲の外のとき、または 4 バイト目（X）を Y と見なして範囲の外のときは、次の番地が 4 の倍数に戻る。
  - ドット 65〜256 の `$2003`・`$2004`・OAM DMA の書き込みは、その行の始まりを変えない（`PpuSprites.keepStart`）。
  - ドット 65 で描画が有効だった行だけ、OAMADDR を始まりに使う（`picksFromStart`）。選んだあとで描画を切り、OAM DMA が走っても、DMA の途中の番地は始まりにならない。
  - 入れていないもの: ドット 65〜256 の書き込みで、選んでいる最中の番地がその場でずれる動き。
- `$2007` の読み出しは内部の読み出しバッファを返し、返したあとでバッファを読み直す。パレットの番地では 6 bit のパレットの値をすぐ返し、バッファにはその「下」の番地のネームテーブルの値を入れる（`readPpuData` の `addr &&& 0x2FFFus`）。パレットを読んだ値の上 2 bit は PPU の open bus（「The byte returned when reading palettes contains PPU open bus in the top 2 bits」）。
- `$2007` の読み書きは、`$2000` の bit2 で決めた 1 か 32 だけ v を進める。
- 描画中の `$2007` の読み書きは、bit2 に関わらず、v を横に 1 タイル、縦に 1 行を同時に進める（`Bus.afterDataAccess`、`PpuBackground.stepScroll`）。出典は https://www.nesdev.org/wiki/PPU_scrolling の「$2007 reads and writes」。番地のバスは背景とスプライトの読み込みが使っているので、v の番地は MMC3 の割り込みに数えない。
  - 入れていないもの: ドット 257 より後ろで進めた横の 1 タイル（次の行の頭で t から写し直す）と、背景の読み込みが v を進めるのと同じドットに重なったときに 1 回しか進まない動き。
  - 確かめる試験 ROM: AccuracyCoin の `$2007 read w/ rendering`。

## スクロールのレジスタ v / t / x / w（`Ppu/PpuRegisters.fs`、`Ppu/PpuBackground.fs`）

出典: https://www.nesdev.org/wiki/PPU_scrolling

- v と t は 15 bit、x は 3 bit、w は 1 bit。
- `$2000` の書き込みは bit0-1 を t の bit10-11 に入れる（`writeCtrl`）。
- `$2002` の読み出しは w を 0 にする。
- `$2005` の 1 回目は上 5 bit を t の粗い X に、下 3 bit を x に入れて w を 1 にする。2 回目は下 3 bit を t の細かい Y に、上 5 bit を粗い Y に入れて w を 0 にする（`writeScroll`）。
- `$2006` の 1 回目は下 6 bit を t の bit8-13 に入れ、t の bit14 を 0 にする。2 回目は t の下位バイトに入れて、t を v に写す（`writePpuAddr`）。
- 粗い X の進め方: 31 なら 0 に戻して横のネームテーブルを切り替える（`incrementCoarseX`）。
- Y の進め方: 細かい Y を進め、あふれたら粗い Y へ。粗い Y が 29 なら 0 に戻して縦のネームテーブルを切り替え、31 なら切り替えずに 0 に戻る（`incrementFineY`）。
- 描画しているとき、dot 256 で Y を進め、dot 257 で横の bit（`0x041F`）を t から v へ写す（`copyHorizontal`）。プリレンダーラインの dot 280〜304 で縦の bit（`0x7BE0`）を t から v へ写す（`PpuTiming.applyPreRender`、`copyVertical`）。
- タイルの番地は `0x2000 | (v & 0x0FFF)`、属性の番地は `0x23C0 | (v & 0x0C00) | ((v >> 4) & 0x38) | ((v >> 2) & 0x07)`（`nametableAddr`、`attributeAddr`）。

## VBlank と NMI（`Ppu/PpuTiming.fs`、`Ppu/PpuRegisters.fs`、`Bus/CpuPpuSync.fs`）

出典: https://www.nesdev.org/wiki/PPU_registers 、https://www.nesdev.org/wiki/NMI 、https://www.nesdev.org/wiki/PPU_frame_timing

- VBlank の bit はライン 241 の dot 1 で立ち、読まれなければプリレンダーラインの dot 1 で落ちる（`PpuTiming.advanceClock` の `cycle' = 1`）。
- PPU は VBlank の bit と NMI 有効の両方が 1 のときだけ /NMI を下げる（NMI のページ）。
- NMI 有効を 0 から 1 にしたとき VBlank の bit が 1 なら、すぐ NMI が出る（`writeCtrlAt` の `armsNmi`）。
- ライン 241 の dot 0（bit が立つ 1 ドット前）に `$2002` を読むと 0 が返り、bit は落ちる。そのフレームの NMI も出ない。同じドットや 1 つあとに読んだときは 1 が返り、bit は落ち、NMI は出ない（PPU_frame_timing）。PPU_registers は「NMI is also suppressed when this occurs, and may even be suppressed by reads landing on the following dot or two.」と書く。`AtVblankNmiRace` はこれを形にしたもの。

仕様に無い値:

- 読み出しで NMI を取り消す幅（`state.Cycle < 3`、ドット 0〜2）。wiki は「1 つか 2 つあと」と幅を言い切っていない。2 つあとまでを含めた。
- NMI 有効を 1 から 0 にしたとき NMI を取り消す幅（`writeCtrlAt` の `disarmsNmi`、ライン 241 のドット 0〜2）。wiki に書き込みの側の幅は無い。NMI のページの「両方が 1 のときだけ /NMI を下げる」から、読み出しと同じ幅にした。
- コードの中では VBlank の bit をライン 241 のドット 0 に入るときに立て、ドット 0 の読み出しには 0 を見せる。CPU から見える振る舞いは wiki の dot 1 と同じになる。

## フレームとラインの時刻（`Ppu/PpuTiming.fs`、`Ppu/Ppu.fs`、`Bus/CpuPpuSync.fs`）

出典: https://www.nesdev.org/wiki/PPU_rendering 、https://www.nesdev.org/wiki/PPU_frame_timing 、https://www.nesdev.org/wiki/Cycle_reference_chart

- 1 フレームは 262 ライン、1 ラインは 341 ドット（`CyclesPerLine`）。描画しないときのフレームは 341 × 262 = 89342 ドット。
- ライン 0〜239 が見えるライン、240 が描画のあと、241〜260 が VBlank、261 がプリレンダーライン（`VBlankScanline = 241`、`PreRenderScanline = 261`）。
- 見えるラインの dot 0 は休み、1〜256 で背景のタイルを読み、257〜320 で次のラインのスプライトを読み、321〜336 で次のラインの最初の 2 タイルを読み、337〜340 でネームテーブルを 2 回読む（`visiblePhase`）。
- 背景かスプライトのどちらかが有効なとき、奇数フレームはプリレンダーラインの (339, 261) から (0, 0) へ飛んで 1 ドット短い（`oddFrameSkip`）。
- 飛ばすかどうかは、プリレンダーラインのドット 338 へ進むときの `$2001` の bit 3・4 で決める（`OddSkipDot = 338`）。この値は上の出典に無い。`ppu_vbl_nmi` の 10-even_odd_timing が通る値を 335〜340 で探し、通ったのは 338 だけだった。
- NTSC では CPU の 1 サイクルが PPU の 3 ドット（`CpuPpuSync.tickCpuCycle` の 3）。

## スプライト（`Ppu/PpuSprites.fs`、`Ppu/PpuRegisters.fs`）

出典: https://www.nesdev.org/wiki/PPU_OAM 、https://www.nesdev.org/wiki/PPU_sprite_priority 、https://www.nesdev.org/wiki/PPU_sprite_evaluation

- OAM の 4 バイトは Y、タイル、属性、X の順（`OamY` `OamTile` `OamAttr` `OamX`）。
- Y は 1 ライン遅れて出るので、書いた値 + 1 のラインから描く（`rebuildOamIndex` と `evaluateSprites` の `+ 1`）。$EF〜$FF を書くと画面の下に隠れる。
- 属性の bit0-1 がパレット（4〜7）、bit5 が背景との前後（0 で前、1 で後ろ）、bit6 が左右反転、bit7 が上下反転。bit2-4 は無く、読むと 0 になる（`writeOamData` の `0xE3`）。
- 8x16 では `$2000` のパターンテーブルの bit を見ず、タイル番号の bit0 で $0000 / $1000 を選ぶ。上半分のタイルは bit0 を落とした番号、下半分は次の番号（`spritePatternAddr`）。上下反転は 2 枚のそれぞれを反転し、位置も入れ替える（`height - 1 - row`）。
- 1 ラインに描くのは、範囲に入った最初の 8 個（`count < 8`）。
- スプライト同士は OAM の番地が小さいほうが前。いちばん小さい番号の不透明な画素が、前後の bit にかかわらず勝ち、後ろ向きでもそれより大きい番号のスプライトを隠す（`claimedGen`）。勝ったスプライトの前後の bit で、不透明な背景の前に出るかを決める（`shouldDraw`）。
- 背景とスプライトのどちらも有効でないときは描画が止まる。片方でも有効なら評価は動き、スプライトは隠れるだけ（`Ppu.renderVisibleScanline` が BG と SPR のどちらかで評価する）。

## スプライト 0 ヒット（`Ppu/PpuSprites.fs`、`Ppu/PpuTiming.fs`）

出典: https://www.nesdev.org/wiki/PPU_OAM 、https://www.nesdev.org/wiki/PPU_registers 、https://www.nesdev.org/wiki/PPU_rendering

- スプライト 0 の不透明な画素が、背景の不透明な画素に重なったときに立つ。背景の後ろにいても当たる（`renderSprites` は前後の bit を見ずに判定する）。
- X=255 では当たらない（`px <> 255`）。
- 画像がドット 2 から始まるように振る舞い、旗は早くてドット 2 で立つ。画素 x の当たりはドット x + 2 から見える（`HitDelay`）。描くのは 256 ドット目にまとめるので、その前に `$2002` を読まれたときだけ `settleZeroHit` で先に決める。
- 背景かスプライトのどちらかが `$2001` で無効なら当たらない。左端 8 ドットを隠しているときは X=0〜7 でも当たらない（`leftClipActive`）。
- プリレンダーラインの頭でスプライト 0 ヒットとスプライトのあふれの bit を落とす（`wrapScanline`）。

## スプライトのあふれ（`Ppu/PpuSprites.fs`）

出典: https://www.nesdev.org/wiki/PPU_sprite_evaluation

- 見える走査線のドット 65〜256 で OAM を先頭から評価する。プリレンダーラインでは評価しない。背景とスプライトの片方でも有効なら評価は動く（`settleOverflow`）。
- 奇数ドットで読み、偶数ドットで書く。ここから、範囲内の体は 4 バイトで 8 ドット、範囲外の体は Y だけで 2 ドットと数える（`overflowDot`）。1 体あたりのドット数そのものは出典に書かれていない。
- 8 体見つけたあとは、範囲外のたびに体の番号と体の中のバイトの番号が両方進む。タイル番号・属性・X を Y として読むので、誤って立つことも見逃すこともある。
- 旗が立つのは、見つけた読みの次のドット（`OverflowDelay`）。出典に書かれていない。`sprite_overflow_tests` の `3.Timing` が通るのは -1〜3 で、その中から選んだ。

## PPU のメモリとミラー（`Ppu/PpuMemory.fs`、`Ppu/PpuBus.fs`）

出典: https://www.nesdev.org/wiki/PPU_memory_map 、https://www.nesdev.org/wiki/Mirroring 、https://www.nesdev.org/wiki/PPU_palettes

- $0000〜$0FFF と $1000〜$1FFF がパターンテーブル、$2000〜$2FFF が 4 枚のネームテーブル（各 $3C0 バイトと属性 64 バイト）、$3F00〜$3F1F がパレット RAM、$3F20〜$3FFF はその繰り返し（`paletteIndex` の `&&& 0x1F`）。
- 本体の PPU 用 RAM は 2 KB（`vram` の 2048）。$3000〜$3EFF はふつう $2000〜$2EFF の繰り返し（`nametableIndex` の `&&& 0x0FFF`）。
- 横ミラーは PPU の A11 を、縦ミラーは A10 を CIRAM の A10 につなぐ。横ミラーは 0, 0, 1, 1、縦ミラーは 0, 1, 0, 1 の並びになる（`applyMirror`）。1 画面のミラーは一部のマッパーだけ（`SingleScreenLower` / `SingleScreenUpper`）。
- パレット RAM の 1 バイトは 6 bit の色番号。各パレットの 0 番は背景とスプライトで同じ記憶を使い、$3F00 と $3F10 のどちらから書いても背景色が変わる（`paletteIndex` の `a &&& 0x13 = 0x10`）。
- 背景色（$3F00）は、背景とスプライトがどちらも透明なところに出る（`renderScanline` の `bgColor`）。

## パターンテーブルと属性テーブル（`Ppu/PpuBackground.fs`、`Ppu/PatternRender.fs`、`Ppu/NametableRender.fs`）

出典: https://www.nesdev.org/wiki/PPU_pattern_tables 、https://www.nesdev.org/wiki/PPU_attribute_tables 、https://www.nesdev.org/wiki/PPU_rendering

- 1 タイルは 16 バイトで、2 枚の面からなる。1 枚目が色番号の bit0、8 バイトあとの 2 枚目が bit1（`patternRowAddr` の `plane * 8`、`tilePixels` の `row + 8`）。番地は `0HNNNN NNNNPyyy`。
- パターンテーブルは 256 タイルずつ 2 つ（`renderTable` の 256 タイル）。
- 1 タイルは 4 回読む: ネームテーブル、属性、パターンの下位、上位（`fetchTile`）。
- 属性テーブルは各ネームテーブルの最後の 64 バイト（$23C0 から）。1 バイトが 32×32 ドットを受け持ち、16×16 ずつ 4 つに分ける。bit7-6 が右下、5-4 が左下、3-2 が右上、1-0 が左上（`attributePalette` と `NametableRender` の `shift`、`attrPos`）。

## MMC3 へ知らせる A12 の時刻（`Ppu/Ppu.fs`）

出典: https://www.nesdev.org/wiki/MMC3

- 背景が $0000、スプライトが $1000 なら、カウンタはそのラインの dot 260 で減る（`emitA12Schedule` の 260 でスプライトの番地を知らせる）。
- 背景が $1000、スプライトが $0000 なら、前のラインの dot 324 で減る（324 で背景の番地を知らせる）。

仕様に無い値:

- dot 4 で背景の番地を知らせること。wiki の MMC3 のページに dot 4 は無い。PPU_rendering の、1 タイルをネームテーブル・属性・パターンの順に 2 ドットずつ読む並びから、最初のパターンを読む手前に置いた。

## PPU の I/O バス（`Ppu/PpuRegisters.fs`）

出典: https://www.nesdev.org/wiki/Open_bus_behavior 、https://www.nesdev.org/wiki/PPU_registers

- PPU のどのポートへの書き込みも、値を I/O バスに載せる（各 `write*` の `PpuState.driveOpenBus`）。
- `$2004` と `$2007` の読み出しは、読んだバイトをバスに載せる。
- `$2002` の読み出しは bit7-5 だけをバスに載せ、残りはそのまま（`readStatusAt` の `0xE0` と `0x1F`）。
- 書き込み専用のポートを読むと、バスの値が返る。
- バスの各ビットは、1 で載せ直されないまま約 600 ミリ秒たつと 0 に落ちる（blargg の `ppu_open_bus` の readme）。`OpenBusFrames` の 36 コマは NTSC の 60 コマ/秒で約 600 ミリ秒。
- 落ちるまでの時間は、下位 5 ビット・ビット 5・上位 2 ビットの 3 組で別々に数える（`OpenBusAge`）。`$2002` の読み出しは上位 3 ビットだけ、パレットの `$2007` の読み出しは下位 6 ビットだけを載せ直すため。

仕様に無い値:

- 約 600 ミリ秒を選び、コマの境目で落とすこと。実機の時間は本体と温度で変わり（readme）、wiki の PPU_registers は、少なくとも 1 ビットは 3〜30 ミリ秒で落ちると書く。ここでは試験 ROM の readme に合わせ、どのビットも同じ長さにした。
- PAL と Dendy でも 36 コマで数えること（50 コマ/秒なので約 720 ミリ秒になる）。

## リセット（`Ppu/PpuState.fs`）

出典: https://www.nesdev.org/wiki/PPU_power_up_state

- リセットで PPUCTRL と PPUMASK は 0、`$2005` / `$2006` の w は 0、PPUSCROLL は $0000、`$2007` の読み出しバッファは $00、奇数フレームの印は「いいえ」（`softReset` の `FrameCount` を偶数に戻す）。
- OAMADDR と PPUADDR（v）はリセットで変わらない。パレットとネームテーブルの RAM も変わらない。
- 電源を入れたときは PPUCTRL、PPUMASK、OAMADDR、PPUSCROLL、PPUADDR、読み出しバッファがどれも 0（`create`）。
- 電源を入れたときのパレット RAM の 32 バイト（`PpuMemory` の `palette`）は、`blargg_ppu_tests_2005.09.15b` の power_up_palette が持つ表と同じ値。作者の実機 1 台の値で、readme も機体ごとに違うはずだと書いている。決まった値が無い所なので、この ROM に合わせた。

## .pal ファイル（`Ppu/PalFile.fs`）

上の「パレット（`Ppu/Palette.fs`）」を広げる。

出典: https://www.nesdev.org/wiki/PPU_palettes

- .pal ファイルは、パレットの値ごとに 8 bit の sRGB の 3 バイトを並べたもの（`parse` と `toBytes` は R、G、B の順）。

仕様に無い値:

- 受け付ける大きさ 192 バイトと 1536 バイト（`Bytes64`、`Bytes512`）。wiki に大きさは無い。192 は 64 色 × 3 バイト。1536 は強調の 3 bit の 8 通り × 64 色 × 3 バイトで、読むのは頭の 64 色だけ。

## APU のクロック（`Apu/Apu.fs`）

出典: https://www.nesdev.org/wiki/APU

- `ApuClockHz = 1_789_773` は NTSC の CPU のクロック 1.789773 MHz。
- 実物では、矩形波・ノイズ・DMC のタイマは 2 CPU サイクルに 1 回、三角波のタイマは毎 CPU サイクル動く。
- Core の `tickCpuCycle` は、矩形波とノイズを `EvenCycle` が偽のときだけ進め、三角波と DMC は毎 CPU サイクル進める。DMC の `rateTable` は CPU サイクルの値なので、周期の長さは wiki と同じになる。

仕様に無い値:

- 出力の標本化 `OutHz = 44_100`。5 つのチャンネルの音量を CPU サイクルごとに混ぜる式に通し、前のサンプルからの 40〜41 サイクルを平均する（`addPulse`、`addTnd`、`currentSample`）。瞬間の値を拾うと、ノイズのように 22050 Hz を越える音が低い音に化ける。式は直線ではないので、先に平均してから式に通すと、音量が切り替わるサンプルだけ大きめに出る。
- 式の値は 2 の 24 乗倍の整数の表で持つ（`Mixer.pulseLevel`、`Mixer.tndLevel`）。まとめて進めても 1 サイクルずつ進めても、合計が 1 も違わない。
- 拡張音源は、サンプルを出す瞬間の値を使う。
- 途中の合計はセーブデータに入れない。読み込んだ直後の 1 サンプルだけ、読み込んだあとのサイクルの平均になる。
- 確かめる試験 ROM: `volume_tests/volumes.nes`。付いている実機の録音と、音の大きさの釣り合いを比べる。

## フレームカウンタ（`Apu/FrameCounter.fs`、`Apu/Apu.fs`）

出典: https://www.nesdev.org/wiki/APU_Frame_Counter

- `$4017` の bit7 がモード（0 で 4 ステップ、1 で 5 ステップ）、bit6 が IRQ の禁止。
- 表は APU サイクルで書かれていて、2 CPU サイクルが 1 APU サイクル。4 ステップは 3728・7456・11185・14914 で quarter frame、7456 と 14914 で half frame。5 ステップは 3728・7456・11185・18640 で quarter frame、7456 と 18640 で half frame。
- quarter frame はエンベロープと三角波の linear counter を、half frame は長さカウンタとスイープを進める（`clockQuarter`、`clockHalf`）。
- 4 ステップでは、表の終わりの 14914 と 0（14915）の行で、I bit が 0 なら割り込みフラグを立てる。NTSC で 29830 CPU サイクルごと（`Period4 = 29830`）。5 ステップではフラグを立てない。
- フラグは 3 CPU サイクル続けて立て直す。I bit が 1 でも、始めの 2 サイクル（29828 と 29829）はフラグだけが立ち、3 サイクル目（29830）で下りる。IRQ の線は動かない（`tickCpuCycle`、`irqAsserted`）。出典は AccuracyCoin（https://github.com/100thCoin/AccuracyCoin）の Frame Counter IRQ の E〜M。
- `$4017` を書くとカウンタを 0 に戻す。APU サイクルの途中の書き込みなら 3 CPU サイクル後、APU サイクルの間なら 4 CPU サイクル後（`FrameCounter.write` の `ResetDelay` の 3 / 4）。
- bit7 を立てて書くと、quarter frame と half frame を 1 回ずつ出す。
- I bit を立てて `$4017` を書くと割り込みフラグを下ろす。`$4015` を読んでも、次の get で下ろす（「`$4015`」の節）。

仕様に無い値:

- CPU サイクルの番号 7457・14913・22371・29828・29829・29830（4 ステップ）と 37281・37282（5 ステップ）。wiki の表の APU サイクルを、GET を 2n、PUT を 2n + 1 として CPU サイクルに直した値。wiki に CPU サイクルの列は無い。
- 遅れ 3 / 4 のどちらを使うかを `EvenCycle` で選ぶ対応。wiki は「APU サイクルの途中か間か」とだけ書く。
- bit7 を立てたときの quarter / half frame を、書いた瞬間に出す（`Apu.writeRegister` の `0x4017`）。wiki はいつ出るかを書いていない。

## 長さカウンタ（`Apu/LengthCounter.fs`、`Apu/PulseChannel.fs`、`Apu/TriangleChannel.fs`、`Apu/NoiseChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Length_Counter

- `LengthCounter.table` の 32 個は wiki の表と 1 つずつ一致する（$00 = 10、$01 = 254、… $1F = 30）。
- `$4003` などの bit7-3 を表の番号にする（`value >>> 3`）。有効のときだけ読み込む。
- フレームカウンタで進められたとき、0 か halt なら減らさない（`clockLength`）。
- `$4015` で無効にすると 0 にし、また有効にするまで変えられない（`setEnabled`）。
- half frame の直前の書き込みは、数えたあとに効く。止めの書き換えは、前の値で数えてから変わる。積み直しは、長さが残っていれば無視し、0 なら減らさずに効く（`haltWritten`、`reloadWritten`）。出典は `blargg_apu_2005.07.30` の tests.txt の 10 と 11。
- halt の bit は、矩形波とノイズではエンベロープの loop と同じ bit（bit5）。

## エンベロープ（`Apu/PulseChannel.fs`、`Apu/NoiseChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Envelope

- `$4000` / `$4004` / `$400C` の bit5 が loop、bit4 が constant volume、bit3-0 が V。
- start フラグが立っていれば、decay を 15 にして divider に V を入れる。そうでなければ divider を進め、0 のときに V を入れ直して decay を進める。decay が 0 のときは loop なら 15 に戻す（`clockEnvelope`）。
- constant volume なら V をそのまま、そうでなければ decay を音量にする（`output`）。
- `$4003` / `$4007` / `$400F` の書き込みで start フラグを立てる。

## スイープ（`Apu/PulseChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Sweep （APU_Pulse の「Sweep control」へ転送される）

- `$4001` / `$4005` は EPPP NSSS。E が有効、PPP が divider の周期、N が negate、SSS がシフト量。書くと reload フラグを立てる。
- 変化量は今の周期をシフトしたもの。negate のとき、矩形波 1 は −c − 1（1 の補数）、矩形波 2 は −c（2 の補数）を足す（`sweepTarget`）。
- 目標が $7FF より大きいか、今の周期が 8 より小さければ音を消す。スイープが無効でも消す（`sweepMuted`）。
- half frame で、divider が 0・有効・シフト量が 0 でない・消していない、がそろったときだけ周期を目標に替える。divider が 0 か reload が立っていれば P を入れて reload を下ろし、そうでなければ 1 減らす（`clockSweep`）。

## 矩形波（`Apu/PulseChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Pulse

- `dutyTable` の 4 行は wiki の並び（0 1 0 0 0 0 0 0 / 0 1 1 0 0 0 0 0 / 0 1 1 1 1 0 0 0 / 1 0 0 1 1 1 1 1）と一致する。
- `$4000` の bit7-6 が duty。周期は 11 bit で、`$4002` が下位 8 bit、`$4003` の bit2-0 が上位 3 bit。
- タイマは 2 CPU サイクルに 1 回動き、周期は 11 bit の値に 1 を足したもの（0 で値を入れ直すので、周期 + 1 回で 1 歩）。
- `$4003` を書くと sequencer を先頭に戻し（`DutyStep <- 0`）、エンベロープを始め直す。
- 出力が 0 になるのは、sequencer の値が 0、スイープで消している、長さカウンタが 0、のどれか（`output`）。

## 三角波（`Apu/TriangleChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Triangle

- `sequence` の 32 個は 15 から 0 へ下がり、0 から 15 へ上がる。wiki の並びと一致する。
- `$4008` の bit7 が control（長さカウンタの halt を兼ねる）、bit6-0 が linear counter の reload 値。`$400A` / `$400B` で 11 bit の周期。
- タイマは毎 CPU サイクル動く。sequencer は linear counter と長さカウンタが両方 0 でないときだけ進む（`clockTimer`）。
- quarter frame で、reload フラグが立っていれば reload 値を入れ、そうでなく 0 でなければ 1 減らす。control が 0 なら reload フラグを下ろす（`clockLinear`）。
- `$400B` の書き込みで reload フラグを立てる。

仕様に無い値:

- 周期が 2 より小さいときに出力を 0 にする（`output` の `TimerPeriod < 2`）。wiki は、超音波の周期は外の回路で平らになり、およそ半分の高さの一定の出力になると書く。周期 0 で音を消すゲームがあり、切り替えでぷつっと鳴るとも書く。0 にしたのは、この実装の決め方。

## ノイズ（`Apu/NoiseChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_Noise

- `periodTable` の 16 個は NTSC の表（4, 8, 16, 32, 64, 96, 128, 160, 202, 254, 380, 508, 762, 1016, 2034, 4068）と一致する。wiki の単位は CPU サイクル。
- `$400E` の bit7 がモード、bit3-0 が表の番号。`$400C` は `..LC VVVV`、`$400F` は `LLLL L...`。
- シフトレジスタは 15 bit。bit0 と、モードなら bit6・そうでなければ bit1 の XOR を作り、右へ 1 つずらして bit14 に入れる（`clockTimer`）。
- 電源を入れたときは 1（`Shift = 1`）。
- bit0 が 1 か長さカウンタが 0 なら、音量を出さない（`output`）。

- `Apu.tickCpuCycle` はノイズのタイマを 2 CPU サイクルに 1 回進める。タイマは 0 の次で入れ直すので、入れ直す値は「表の値 ÷ 2 − 1」にする。これで表の値の CPU サイクルごとに 1 回シフトする。
- 93 段のノイズの高さは、wiki の表（`$400E` に `$82` で 1202.8 Hz）と、`volume_tests` に付いている実機の録音（1202 Hz）で確かめた。
- `shiftMany` は何回ぶんかをまとめてずらす。新しく入る bit は元の 15 bit だけで決まる範囲（bit1 のとき 14 回、bit6 のとき 9 回）までを 1 度に計算する。

## DMC（`Apu/DmcChannel.fs`）

出典: https://www.nesdev.org/wiki/APU_DMC

- `rateTable` の 16 個は NTSC の表（428, 380, 340, 320, 286, 254, 226, 214, 190, 160, 142, 128, 106, 84, 72, 54。単位は CPU サイクル）と一致する。
- `$4010` は IL.. RRRR。I が IRQ の有効、L が loop、R が表の番号。I を下ろすと IRQ のフラグも下ろす。
- `$4011` は 7 bit の出力をそのまま書く。
- 開始番地は $C000 + A × 64、長さは L × 16 + 1 バイト。
- 読み出しの番地は $FFFF を越えると $8000 に戻る。1 バイト読むごとに残りを 1 減らす。0 になったとき、loop なら始めからやり直し、そうでなく I が立っていれば IRQ のフラグを立てる（`provideByte`）。
- 出力は 8 bit のシフトレジスタを右へずらしながら、1 なら 2 足し（126 より小さいときだけ）、0 なら 2 引く（1 より大きいときだけ）。`OutputLevel <= 125` と `>= 2` の条件がこれに当たる。
- 8 bit を使い切ったら、サンプルバッファに値があればシフトレジスタへ移す。無ければ次の 8 回は出力を変えない（`Silence`）。

確かめる試験 ROM: Damian Yerrick の `dpcmletterbox/dpcmletterbox.nes`。DMC の IRQ で背景を出して消す。窓の端は、付いているソース（`src/reset.s`）の命令のサイクルから出した位置と比べる。

## `$4015`（`Apu/Apu.fs`）

出典: https://www.nesdev.org/wiki/APU 、https://www.nesdev.org/wiki/APU_DMC

- 書き込み: bit0〜3 を 0 にしたチャンネルは長さカウンタを 0 にする。bit4 が 0 なら DMC の残りを 0 にし、1 なら残りが 0 のときだけ始めから鳴らし直す。値に関係なく DMC の IRQ のフラグを下ろす。
- 読み出し: bit0〜3 は各チャンネルの長さカウンタが 0 でないか、bit4 は DMC の残りが 0 でないか、bit6 はフレームの割り込み、bit7 は DMC の割り込み（`readStatus`）。
- 読むとフレームの割り込みフラグを下ろす。下りるのは読んだ瞬間ではなく、次の get のサイクルに移るとき。put で読めば次のサイクル、get で読めばその次のサイクルになる（`FrameIrqClear`）。出典は AccuracyCoin（https://github.com/100thCoin/AccuracyCoin）の Frame Counter IRQ の 6 と 7。
- 読んでも DMC の割り込みフラグは下ろさない。
- IRQ の線はフレームの割り込みと DMC の割り込みのどちらかで立つ（`irqAsserted`）。

## ミキサー（`Apu/Mixer.fs`、`Apu/Apu.fs`）

出典: https://www.nesdev.org/wiki/APU_Mixer

- `pulseOut` は pulse_out = 95.88 / ((8128 / (pulse1 + pulse2)) + 100)。
- `tndOut` は tnd_out = 159.79 / ((1 / ((triangle / 8227) + (noise / 12241) + (dmc / 22638))) + 100)。
- 組の値がすべて 0 のときは、0 で割らずに 0 とする。
- 入力は矩形波・三角波・ノイズが 0〜15、DMC が 0〜127。出力はおよそ 0.0〜1.0 で、`mix` は 2 つを足す。

仕様に無い値:

- 合わせた値を −1.0〜1.0 に切り、32767 を掛けて 16 bit にする（`currentSample`）。

## 拡張音源の大きさ（`Mapper/ExpansionVolume.fs`）

出典: https://www.nesdev.org/wiki/NSFe の mixe（既定の音量）、https://www.nesdev.org/wiki/NES_2.0_submappers の mapper 19、実機の測定は https://forums.nesdev.org/viewtopic.php?t=17741

APU の音量 15・デューティ 50% の矩形波を 0 dB として、同じ高さの矩形波を鳴らしたときの大きさ。

| 音源 | 大きさ | 鳴らし方 |
|---|---|---|
| VRC6 | 0 dB | 音量 15 |
| MMC5 | 0 dB | 音量 15 |
| VRC7 | +11.0 dB | 音量の最大。変調 2:1・50%・フィードバック最大の、矩形波に近い音色 |
| Sunsoft 5B | −1.3 dB | 音量 12。増幅器が大きい音で直線からずれるので、最大では比べない |
| Namco 163 | submapper 3 が +11.0〜+13.0 dB、4 が +16.0〜+17.0 dB、5 が +18.0〜+19.5 dB | 1 チャンネル・音量 15 |

- Namco 163 は、カートの抵抗で大きさが違う。submapper の範囲の真ん中（12.0・16.5・18.75 dB）にする。submapper 1 と 2 は音なし。
- iNES 1.0 のヘッダには submapper が無い。音を使うゲームのうち submapper が 3 と 4 の 6 本を、nes20db の CRC で見分ける（`HeaderOverride.fs`）。NES 2.0 のヘッダに書いてある submapper は変えない。

| CRC32 | nes20db のタイトル | submapper |
|---|---|---|
| 96773F32 | Digital Devil Story: 女神転生 II (rev0) | 3 |
| 10C9A789 | Digital Devil Story: 女神転生 II (rev1) | 3 |
| 5746A461 | Final Lap | 3 |
| 684B292F | Namco Classic II | 3 |
| 098C672A | 三国志 II: 覇王の大陸 | 3 |
| 9EDBE2E2 | Rolling Thunder | 4 |

- 値は `ExpansionVolume.Unit` を 1 とした、音源の出力 1 段あたりの大きさ。APU の矩形波の振れ幅 0.1494（`pulseOut` に 15 を入れた値）から計算し、VRC7 だけは波形が矩形でないので、`db_vrc7` を鳴らして RMS が +11.0 dB になる値にした。

仕様に無い値:

- Namco 163 の submapper が 0 か分からないときは 5 と同じにする。音を使う市販のゲームは 5 がいちばん多い。
- 5B と VRC7 の増幅器が大きい音で直線からずれることは、まだ入れていない。

確かめる試験 ROM: nes-audio-tests の `db_vrc6a`・`db_vrc6b`・`db_vrc7`・`db_n163`・`db_5b`・`db_mmc5`（`ExpansionVolumeTests`）。

## 電源とリセット（`Apu/Apu.fs`、`Apu/FrameCounter.fs`、`Apu/DmcChannel.fs`）

出典: https://www.nesdev.org/wiki/CPU_power_up_state 、https://www.nesdev.org/wiki/APU

- 電源を入れたとき、`$4000`〜`$4013` は 0、`$4015` は 0（すべて無効）、`$4017` は 0（フレーム IRQ は有効）。`initial` の値はこれに合う（DMC の開始番地 $C000、rate の番号 0、出力 0 など）。
- リセットは `$4015` に $00 を書いたのと同じ（APU のページ）。`softReset` はまず `$4015` に 0 を書く。
- リセットで `$4017` は変わらない。三角波の位置は 0（出力 15）に戻る。`$4011` は bit0 だけ残る（`OutputLevel &&& 1`）。

仕様に無い値:

- リセットで `$4017` に前と同じ値を書き直し、フレームカウンタの位置を 0 に戻し、割り込みフラグを下ろす。wiki はリセット後の `$4017` を「変わらない」とだけ書き、カウンタの位置とフラグには触れていない。

## マッパー

マッパーごとのレジスタ・バンクの並び・ミラー・PRG-RAM の出典。IRQ のカウンタ、Bandai の EEPROM、MMC5 の ExRAM、Sunsoft 5B と VRC7 の音源、mapper 185 と 228 は上の節にある。ここではそれ以外を書く。上の節に足すものは、どの節を広げるかを見出しの次の行に書いた。

どのマッパー番号をどのファイルに振るかは `Mapper/MapperState.fs` の `Mapper.create` にある。

## NROM（mapper 0、`Mapper/Mapper0.fs`）

出典: https://www.nesdev.org/wiki/NROM

- PRG-ROM は 16 KB か 32 KB。16 KB のとき `$C000-$FFFF` は `$8000-$BFFF` の写し。コードは PRG の長さで割った余りで読む。
- ヘッダの PRG が 48 KB のものは NROM-368。頭の 2 KB を捨て、残りの 47104 バイトを `$4800-$FFFF` に置く。`$6000-$7FFF` も ROM なので PRG-RAM は付けない。wiki では市販の ROM に使われていない。出典: https://www.nesdev.org/wiki/NROM-368
- 確かめる試験 ROM: `nrom368/test1.nes`（`$4800` から始まる）と `nrom368/fail368.nes`（PRG 32 KB が `$4800-$7FFF` に出てこないこと）。期待する字は、`test1.c` と `fail368.nes` の機械語から取った。
- CHR は 8 KB で切り替えない。
- ミラーは基板のはんだで決まるので、ヘッダの値を使う。
- `$6000-$7FFF` の PRG-RAM は Family BASIC だけが持つ。`MapperState.prgRamEnabled` は Nrom を常に有効にしている。

## MMC1（mapper 1・155、`Mapper/Mapper1.fs`）

出典: https://www.nesdev.org/wiki/MMC1 、https://github.com/pinobatch/little-things-nes/tree/master/mmc1a

- `$8000-$FFFF` への書き込みは bit0 を 1 bit ずつ送る。5 回目で、番地の bit14-13 が選ぶレジスタに写し、シフトレジスタを空にする。
- bit7 が立った書き込みはシフトレジスタを空にし、`$C000-$FFFF` を最後のバンクに固定する（制御レジスタの PRG モードを 3 にする）。
- 続けて 2 サイクル書いたときは 2 回目を無視する。read-modify-write の空書きで立てる `IgnoreNextWrite`（`MapperState.markRmwDummyWrite`）がこれ。
- 制御（`$8000-$9FFF`）: bit1-0 がミラー（0 が 1 画面 A、1 が 1 画面 B、2 が縦ミラー（A10）、3 が横ミラー（A11））。bit3-2 が PRG モード（0・1 は 32 KB で bank の下位 bit を無視、2 は `$8000` を先頭に固定、3 は `$C000` を最後に固定）。bit4 が CHR モード（0 が 8 KB、1 が 4 KB 2 枚）。
- CHR bank 0（`$A000`）は 8 KB モードで下位 bit を無視する。CHR bank 1（`$C000`）は 8 KB モードでは使わない。
- PRG bank（`$E000`）: bit3-0 が 16 KB のバンク。bit4 は MMC1B で PRG-RAM の有効（0 で有効）。
- mapper 155 は MMC1A の基板。MMC1B との違いは `$E000` の bit4 だけ。WRAM は切れず、1 にすると、固定の窓でも bit3 が PRG の A17（上の 128 KB か下の 128 KB か）を決める。
- mapper 155 は、元の `mmc1a` では未確認（焼いた ROM が配られていない）。同じ手順の ROM を `Mapper155Tests` の中で組み立てて見ている。期待する値は、PRG モード 2・3 が `mmc1a` の README にある実機の表、0・1 が同じ README の規則から計算したもの。
- SNROM（CHR ROM 無し・CHR RAM 8 KB・WRAM 8 KB・PRG 256 KB 以下）では、CHR レジスタの bit4（CHR A16）も WRAM を切る。CPU が $6000-$7FFF を読み書きした瞬間の PPU の A12 で、4 KB モードなら `ChrBank0` か `ChrBank1` のどちらの bit4 が効くかを選ぶ（`Bus.snromBlocked`・`PpuTiming.addressA12`）。ほかの MMC1 の板は変えていない。
- A12 は、描いている間は PPU がその瞬間に読むアドレスから出す。8 ドットのうち名前表と属性を読む前の 4 ドットは 0、模様を読む後ろの 4 ドットは模様の表の bit。スプライトを読む 257〜320 でも、名前表を読む 4 ドットは 0 に落とす（wiki の PPU の読み方のとおり）。8x16 のスプライトでは、257〜320 の 8 ドットの枠ごとに、その枠で読むスプライトのタイル番号の bit0 で決める。枠は OAM の順に次の行に掛かるスプライトを数えて決め、空きの枠はタイル $FF として 1 にする。描き始めの前の行（261）では、全部の枠を空きとしている。
- 確かめる試験 ROM: `MMC1_A12/mmc1_a12.nes`。灰色の帯はおよそ DELAY 行になり、ボタンに沿って伸び縮みする。ただし DELAY が大きいほど長くなり（DELAY 58 で 62〜63 行）、コマごとに 1〜2 行揺れる。257〜320 で A12 を立てっぱなしにすると DELAY ぴったりで揺れも消えるが、wiki の読み方と合わないので採っていない。実機とは比べていない。
- SUROM（512 KB）: CHR レジスタの bit4 が 256 KB の外側のバンクを選び、固定されたバンクにも効く。コードは PRG が 16 バンクより多いときに `ChrBank0` の bit4 を使う。
- SXROM（WRAM 32 KB）: CHR レジスタの bit3-2 が 8 KB の WRAM のバンクを選ぶ。NES 2.0 の byte 10 の合計が 32 KB のときだけこの形にし、`ChrBank0` を使う。16 KB の WRAM（SOROM・SZROM）は 8 KB のまま。
- 電源を入れたときに最後のバンクから始まる、という wiki の記述に合わせ、制御レジスタの初期値を $0C にしている。

## UxROM と UN1ROM（mapper 2・94、`Mapper/Mapper2.fs`）

出典: https://www.nesdev.org/wiki/UxROM 、https://www.nesdev.org/wiki/INES_Mapper_094

- `$8000-$BFFF` が切り替える 16 KB、`$C000-$FFFF` が最後の 16 KB に固定。
- バンクの番号は `$8000-$FFFF` に書いた値（UNROM は bit2-0、UOROM は bit3-0）。コードは書いた値をバンクの数で割った余りにする。
- mapper 94 は bit4-2 がバンクの番号（`xxxP PPxx`）。`MapperState.cpuWrite` が `(value >>> 2) &&& 0x07` にしてから `Mapper2.write` に渡す。
- ミラーははんだで決まり、PRG-RAM は無い。
- NES 2.0 の submapper が 2 なら、バスの衝突で、書いた値とその番地の ROM の値の AND になる（`MapperState.cpuWrite`）。出典は https://www.nesdev.org/wiki/NES_2.0_submappers 。1 は衝突なし。0 とヘッダに submapper が無いものは、衝突を見ない（wiki は「mapper 2 と 3 では、使う人に知らせるか、衝突を入れる」。衝突があると動かないソフトがあるので入れていない）。

## mapper 180（`Mapper/Mapper180.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_180

- `$8000-$BFFF` が最初の 16 KB に固定、`$C000-$FFFF` を切り替える。
- バンクの番号は bit2-0（`xxxx xPPP`）。

## CNROM（mapper 3、`Mapper/Mapper3.fs`）

出典: https://www.nesdev.org/wiki/CNROM

- PRG は 32 KB で切り替えない。
- `$8000-$FFFF` に書いた値で 8 KB の CHR を選ぶ。普通の基板は 2 bit、大きい版は 4 bit。コードはバンクの数で割った余りにする。
- ミラーははんだで決まる。
- バスの衝突は UxROM と同じ。

## MMC3（mapper 4、`Mapper/Mapper4.fs`、`Mapper/Mmc3Irq.fs`）

出典: https://www.nesdev.org/wiki/MMC3

- `$8000`（偶数）: bit2-0 が次に書く R0〜R7、bit6 が PRG モード、bit7 が CHR の A12 反転。
- `$8001`（奇数）: 選んだレジスタに書く。R0 と R1 は 2 KB なので下位 bit を無視する。
- PRG: モード 0 は `$8000` が R6、`$A000` が R7、`$C000` が最後から 2 つ目、`$E000` が最後。モード 1 は `$8000` と `$C000` が入れ替わる。
- CHR: 反転 0 は `$0000-$0FFF` が 2 KB 2 枚（R0・R1）、`$1000-$1FFF` が 1 KB 4 枚（R2〜R5）。反転 1 は前後が入れ替わる。
- `$A000`（偶数）の bit0 がミラー。0 が縦ミラー、1 が横ミラー。
- IRQ: `$C000` がラッチ、`$C001` がカウンタを 0 にして次の A12 の立ち上がりでラッチを読み直す、`$E000` が無効にして IRQ を下ろす、`$E001` が有効にする。
- `$2006` は、v が変わる 2 回目の書き込みのときだけ A12 を知らせる。1 回目は t だけが変わる（`Bus.writePpuRegister`）。
- カウンタは A12 の立ち上がりで、0 か読み直しの印があればラッチを入れ、そうでなければ 1 減らす。そのあと 0 で有効なら IRQ。wiki の「新しい振る舞い」（MMC3B/C、submapper 0）で、ラッチが 0 なら毎ラインで IRQ になる。
- submapper 4（NEC の MMC3 と MMC3A）と 1（MMC6）は、カウンタが 0 でない値から 0 になったときと、`$C001` のあとの読み直しで 0 になったときだけ IRQ を出す（`irqOnlyOnReachingZero`）。ラッチが 0 なら 1 回だけ出る。submapper 1 は、https://www.nesdev.org/wiki/NES_2.0_submappers が「Sharp の MMC3 と同じ」と書き、MMC3 のページが「NEC の振る舞いの一部を示す」と書いていて食い違う。`mmc3_test` の 6-MMC6 が後者を求めるので、そちらにした。
- iNES のヘッダには版を書く欄が無いので、`mmc3_irq_tests` の 5.MMC3_rev_A、`mmc3_test` の 6-MMC6、`mmc3_test_2` の 6-MMC3_alt は `HeaderOverride` の CRC32 の表で submapper を入れる。

## TxSROM（mapper 118、`Mapper/Mapper118.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_118

- ネームテーブルは、CHR のバンクレジスタに書いた値の bit7 で選ぶ。
- `$8000` の bit7 で `$1000-$1FFF` 側に回った CHR バンクの bit7 は使わない。コードは CHR モード 0 では R0・R1、モード 1 では R2〜R5 の bit7 を使う。
- `$A000` のミラーは効かない。`MapperState.currentMirror` は TxSRom にヘッダの値を返すが、`Bus.fs` が `Mapper118.ntSources` でネームテーブルを差し替える。

## MMC5 のバンク（mapper 5、`Mapper/Mapper5.fs`、`Mapper/Mmc5Irq.fs`、`Mapper/Mmc5Runtime.fs`）

上の「MMC5 の ExRAM」を広げる。

出典: https://www.nesdev.org/wiki/MMC5

- `$5100` の bit1-0 が PRG モード。0 は `$5117` で 32 KB（bit1-0 を無視）。1 は `$5115` で `$8000-$BFFF`、`$5117` で `$C000-$FFFF`（16 KB は bit0 を無視）。2 は `$5115` で 16 KB、`$5116` と `$5117` で 8 KB ずつ。3 は `$5114`〜`$5117` で 8 KB ずつ。
- `$5114`〜`$5116` の bit7 が 0 なら RAM、1 なら ROM。`$5117` はいつも ROM。
- `$5113` が `$6000-$7FFF` の RAM のバンク。bit7 は無視され、bit6-0 が 8 KB 単位の番号になる（`&&& 0x7F`）。
- PRG RAM の大きさは、NES 2.0 のヘッダなら byte 10 が書いた大きさ（電池の無い分と電池付きの分の合計）。0 なら RAM を付けず、`$6000-$7FFF` と RAM の窓は open bus になる（`INes.declaredNes2PrgRam`、`Mapper5.cpuReadBus`）。iNES 1.0 のヘッダは大きさが分からないので 64 KB にする。
- RAM の大きさを超えた番号は、大きさで折り返す。16 KB を 8 KB の石 2 つとしては扱わず、ひと続きの 16 KB として折り返すのは、この実装で決めたもの。
- 確かめた試験 ROM: rainwarrior の `mmc5ramsize`（21 本）https://forums.nesdev.org/download/file.php?id=16392 。RAM の無いものから 1 MB まで、宣言した大きさのとおりの折り返しになる。CI では走らせていない。
- `$5117` の電源投入時の値は $FF。
- `$5101` の bit1-0 が CHR モード。0 は `$5127` で 8 KB、1 は `$5123` と `$5127` で 4 KB、2 は `$5121`・`$5123`・`$5125`・`$5127` で 2 KB、3 は `$5120`〜`$5127` で 1 KB。
- `$5130` の bit1-0 が CHR のバンク番号の上位。wiki ではバンクを書いた時点の値で決まる。コードは読むときの値を使う。
- `$5128`〜`$512B` は 8x16 のときの背景用。モード 0 は `$512B` で 8 KB、1 は `$512B` で 4 KB、2 は `$5129` と `$512B` で 2 KB、3 は 4 つで 1 KB。モード 1〜3 は `$0000` 側と `$1000` 側に同じものが出る。8x8 のときは背景も `$5120`〜`$5127`。
- `$2007` から見えるのは、8x16 では `$5120`〜`$5127` と `$5128`〜`$512B` のうち最後に書いた組、8x8 では `$5120`〜`$5127`。8x8 にすると「最後に書いた組」は `$5120`〜`$5127` に戻る。実機の報告: https://forums.nesdev.org/viewtopic.php?t=15788
- 8x8 のあいだに `$5128`〜`$512B` を書いたときの「最後に書いた組」は出典に無い。`$5120`〜`$5127` のままにしている。
- セーブは一番外側の `Mmc5ChrBg` に `$5128`〜`$512B` と「最後に書いた組」を持つ。どれかが 0 でないセーブだけ版を 26 にする（`Mmc5ChrBgFormatVersion`）。前の版の Core はこの欄を読み飛ばすので、版で断らせる。全部 0 なら 24 のまま。
- 確かめる試験 ROM: `mmc5test_v2/mmc5test.nes`。選ばれたバンクの番号を画面の字から読み、ROM の並びの表から計算した答えと比べる。
- `$5102` が 2、`$5103` が 1 のときだけ PRG-RAM に書ける（`Mapper5.prgRamWritable`）。
- `$5105` は 2 bit ずつ 4 枚のネームテーブルを選ぶ。0 が CIRAM の 0 枚目、1 が 1 枚目、2 が ExRAM、3 が塗りつぶし。bit1-0 が `$2000`、bit7-6 が `$2C00`。
- `$5106` が塗りつぶしのタイル、`$5107` の bit1-0 が塗りつぶしのパレット。
- `$5203` が IRQ を出すライン、`$5204` の書き込みの bit7 が有効。`$5204` の読み出しは bit7 が IRQ 待ち、bit6 が描画中で、読むと IRQ を下ろす（読み出しは `Bus.fs`）。
- `$5205` と `$5206` に書いた 2 つの値の符号なしの積を、`$5205` が下位、`$5206` が上位で返す（`Mmc5Runtime`）。

## AxROM（mapper 7、`Mapper/Mapper7.fs`）

出典: https://www.nesdev.org/wiki/AxROM

- `$8000-$FFFF` に 32 KB を 1 枚。
- 書いた値の bit4 が 4 枚のネームテーブル全部に使う 1 KB の VRAM を選ぶ（1 画面ミラー）。
- NES 2.0 の submapper が 2 のときだけ、UxROM と同じバスの衝突がある。ほかは衝突なし（wiki の AxROM のページは、0 では衝突をまねないほうがよいと書いている）。

## MMC2（mapper 9、`Mapper/Mapper9.fs`、`Mapper/Mmc2Latch.fs`、`Mapper/Mmc2LatchUnit.fs`）

出典: https://www.nesdev.org/wiki/MMC2

- `$8000-$9FFF` が切り替える 8 KB、`$A000-$FFFF` が最後の 3 つの 8 KB に固定。
- `$A000` の bit3-0 で `$8000` の 8 KB を選ぶ。
- `$B000`・`$C000`・`$D000`・`$E000` は 4 KB の CHR を選ぶ 5 bit。`$B000`/`$C000` は `$0000` 側のラッチが $FD / $FE のとき、`$D000`/`$E000` は `$1000` 側のとき使う。
- `$F000` の bit0 がミラー。0 が縦、1 が横。
- ラッチ 0 は `$0FD8` を読むと $FD、`$0FE8` で $FE。どちらも 1 番地だけ。
- ラッチ 1 は `$1FD8-$1FDF` を読むと $FD、`$1FE8-$1FEF` で $FE。

実装との差:

- `Mmc2Latch.latchEvent` は MMC4 と共通で、ラッチ 0 も `$0FD8-$0FDF` と `$0FE8-$0FEF` の範囲で切り替える。範囲で切り替えるのは MMC4 のページの書き方。
- ラッチはパターンを読んだあとに切り替わるので、きっかけのタイル自体は前のバンクで描く。
- PRG-RAM は PlayChoice 版だけにある。`MapperState.prgRamEnabled` は Mmc2 を無効にしている。

## MMC4（mapper 10、`Mapper/Mapper10.fs`、`Mapper/Mmc2Latch.fs`）

出典: https://www.nesdev.org/wiki/MMC4

- `$8000-$BFFF` が切り替える 16 KB、`$C000-$FFFF` が最後の 16 KB に固定。
- `$A000` の bit3-0 で 16 KB を選ぶ。
- ラッチは `$0FD8-$0FDF` で 0 が $FD、`$0FE8-$0FEF` で 0 が $FE、`$1FD8-$1FDF` で 1 が $FD、`$1FE8-$1FEF` で 1 が $FE。
- `$6000-$7FFF` に 8 KB の PRG-RAM がある。
- CHR とミラーのレジスタは MMC2 と同じ（wiki の MMC4 のページは MMC2 のページを指している）。

## Color Dreams（mapper 11、`Mapper/Mapper11.fs`）

出典: https://www.nesdev.org/wiki/Color_Dreams

- `$8000-$FFFF` の `CCCC LLPP`: bit1-0 が 32 KB の PRG、bit7-4 が 8 KB の CHR。bit3-2 はロックアウトの回避に使い、マッパーとしては読まない。
- ミラーははんだで決まる。
- バスの衝突は UxROM と同じ。

## CPROM（mapper 13、`Mapper/Mapper13.fs`）

出典: https://www.nesdev.org/wiki/CPROM

- PRG は 32 KB で切り替えない。
- CHR-RAM は 16 KB。`$0000-$0FFF` は最初の 4 KB に固定、`$1000-$1FFF` を bit1-0 で選ぶ。

## Bandai FCG のバンク（mapper 16・153・159、`Mapper/BandaiFcg.fs`）

上の「Bandai FCG / LZ93D50」と「Bandai の EEPROM」を広げる。

出典: https://www.nesdev.org/wiki/INES_Mapper_016

- submapper 4（FCG-1/2）は `$6000-$7FFF` だけ、submapper 5（LZ93D50）は `$8000-$FFFF` だけでレジスタに応える。コードの `inBand`。
- `$x000`〜`$x007` が 1 KB の CHR 8 枚。
- `$x008` の bit3-0 が `$8000-$BFFF` の 16 KB。`$C000-$FFFF` は最後の 16 KB に固定。
- `$x009` がミラー。0 が A10（縦ミラー）、1 が A11（横ミラー）、2 が 1 画面の 0 枚目、3 が 1 画面の 1 枚目。
- `$800D` の bit5 が SCL、bit6 が SDA。EEPROM のデータは `$6000-$7FFF` を読んだ bit4 に出る（`MapperState.expansionRead` が `<<< 4` する）。
- mapper 153 は EEPROM の代わりにバッテリ付きの 8 KB の WRAM を持ち、CHR は RAM。コードは mapper 153 で CHR のバンクを切り替えない。

## Jaleco SS88006 のバンク（mapper 18、`Mapper/Mapper18.fs`）

上の「Jaleco SS88006」を広げる。

出典: https://www.nesdev.org/wiki/INES_Mapper_018

- PRG は 8 KB を 3 枚。`$8000`/`$8001` が `$8000`、`$8002`/`$8003` が `$A000`、`$9000`/`$9001` が `$C000`。偶数の番地が下位 4 bit、奇数が上位。`$E000-$FFFF` は最後の 8 KB に固定。
- CHR は 1 KB を 8 枚。`$A000`〜`$D003` を 2 つで 1 枚にし、偶数が下位 4 bit、奇数が上位 4 bit。
- `$F002` がミラー。0 が A11（横ミラー）、1 が A10（縦ミラー）、2 が 1 画面 A、3 が 1 画面 B。

仕様に無い値:

- ミラーの初期値を横にしている。wiki に電源投入時の値は無い。

## Namco 163（mapper 19、`Mapper/Namco163.fs`、`Mapper/Namco163Irq.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_019 （Namco_163 から転送される）

- `$8000-$BFFF` は `$800` ごとに 1 KB の CHR を 8 枚。
- `$C000-$DFFF` は `$800` ごとにネームテーブル 4 枚。値が $E0〜$FF なら CIRAM（偶数が A、奇数が B）、それより小さければ CHR の 1 KB。
- `$E000` の bit5-0 が `$8000` の 8 KB、bit6 が音を止める（`MapperState.applyNamco163SoundEnable`）。
- `$E800` の bit5-0 が `$A000`、`$F000` の bit5-0 が `$C000` の 8 KB。`$E000-$FFFF` は最後の 8 KB に固定。
- `$F800` は音の RAM のアドレスも兼ねる（`MapperState.applyNamco163AudioAddr`）。
- IRQ は 15 bit の上り。`$5000` が下位、`$5800` の bit6-0 が上位で bit7 が有効。CPU サイクルごとに 1 増え、$7FFF に届いたら IRQ を出して止まる。`$5000` か `$5800` を書くと IRQ を下ろす。
- `$4800-$4FFF` が音の RAM の読み書き。

## Namco 163 音源（`Mapper/Namco163Audio.fs`）

出典: https://www.nesdev.org/wiki/Namco_163_audio

- アドレスのポートは bit7 が自動で進める印、bit6-0 がアドレス。自動で進めても $7F で止まり、$00 に戻らない。
- 1 チャンネル 8 バイト。最後のチャンネルが $78-$7F で、1 つ前は 8 バイト手前。周波数 18 bit、位相 24 bit、長さは 256 − (`$xC` の bit7-2 × 4)、波形の位置、音量（下位 4 bit）。
- `$7F` の bit6-4 が C のとき、1 + C 個のチャンネルが鳴る。
- 1 バイトに 4 bit のサンプルが 2 つ。下位の 4 bit が先。
- 出力は (サンプル − 8) × 音量。1 チャンネルを 15 CPU サイクルで更新する。
- 混ぜ方は、鳴っているチャンネルの和をチャンネルの数で割る。wiki はエミュレータがよく使う近似として書き、6 チャンネル以上でやや大きいとも書いている。

仕様に無い値:

- 更新はチャンネル 7（最後）から下へ回す。wiki は順番を書いていない。

## VRC2 と VRC4（mapper 21・22・23・25、`Mapper/Vrc.fs`）

出典: https://www.nesdev.org/wiki/VRC2_and_VRC4

- 番地の線（`Vrc.variantFor`）: mapper 21 は VRC4a の A1/A2 と VRC4c の A6/A7、mapper 22 は VRC2a の A1/A0、mapper 23 は VRC2b・VRC4f の A0/A1 と VRC4e の A2/A3、mapper 25 は VRC4b の A1/A0 と VRC4d の A3/A2。コードは 2 組を OR で重ねて 1 つにしている。
- `$8000` と `$A000` が 8 KB の PRG。VRC4 は `$9002` の bit1 で `$8000` のバンクを `$C000` に移す。固定は最後から 2 つ目と最後の 8 KB。
- `$9000` がミラー。VRC2 は 1 bit（縦・横）、VRC4 は 2 bit（0 が縦、1 が横、2 が 1 画面の下、3 が 1 画面の上）。
- NES 2.0 の submapper があれば、基板を 1 つに決める（`Vrc.variantForBoard`）。21 は 1 が VRC4a、2 が VRC4c。23 は 1 が VRC4f、2 が VRC4e、3 が VRC2b。25 は 1 が VRC4b、2 が VRC4d、3 が VRC2c。0 と submapper の無いヘッダは、上の 2 組を重ねた VRC4 として扱う。
- `$9002` の bit0 が VRC4 の WRAM の有効。VRC2 に切り替えは無い（`Vrc.prgRamEnabled`）。
- VRC2 の `$6000-$6FFF` は 1 bit のラッチ。読むと bit0 が最後に書いた値で、bit7-1 はオープンバス（`Vrc.latchRead`）。`$7000-$7FFF` はオープンバス。wiki は、魂斗羅とがんばれゴエモン 2 がこの読み戻しを待つと書いている。VRC2c（submapper 3 の mapper 25）だけは 8 KB の RAM があり、いつも使える。
- mapper 23 と 25 で基板が決まらないときは、`$9002` に書くまで WRAM を有効にしておく。wiki の「VRC4 の PRG RAM を使えば VRC2 のラッチも同じ効果になる」に合わせた。電源を入れた直後の VRC4 の `$9002` の値は wiki に無い。
- ラッチの値はセーブの `VrcWramEnable` に入れる（VRC2 では使っていなかった欄）。
- セーブを読むときの基板は、読み込む側のカートリッジで決める（`SaveState.mapperFor`）。前の版は VRC2b と VRC2c も VRC4 として動かしていたので、セーブに VRC2 では持てない値が入りうる。VRC2 では PRG の入れ替えと IRQ を捨て、CHR は 8 bit にする。ミラーは VRC2 が見る bit0 だけにし、1 画面の下は縦、1 画面の上は横と読む（`Vrc.withVrc2Limits`）。CPU が拾い終えた IRQ（`Cpu.IrqPending`）は、セーブに VRC4 の IRQ の状態があるときだけ見直し、APU がいま IRQ を出していなければ捨てる。
- CHR は 1 KB を 8 枚。`$B000`〜`$E003` を 2 つで 1 枚にし、下位 4 bit と上位。VRC4 の上位は 5 bit で合わせて 9 bit、VRC2 の上位は 4 bit。
- VRC2a（mapper 22）は CHR のバンクを 1 つ右にずらす（下位 bit を無視する）。`Chr9bitShift`。試験 ROM の m22chrbankingtest は 0〜255 を 8 フレームずつ書くので、128 バンクが 16 フレームずつ出る。
- VRC4 の IRQ は `$F000` が下位 4 bit、`$F001` が上位 4 bit、`$F002` が制御、`$F003` が IRQ を下ろす（`MapperState.applyVrcIrqWrite`）。

## VRC の IRQ（`Mapper/VrcIrq.fs`）

出典: https://www.nesdev.org/wiki/VRC_IRQ

- 制御の bit2 がモード（1 が CPU サイクル、0 がライン）、bit1 が有効、bit0 が IRQ を下ろしたあとの有効。
- 制御を書くと IRQ を下ろしてプリスケーラを戻す。有効の bit が立っていればカウンタにラッチを入れる。
- IRQ を下ろすレジスタは、制御の bit0 を有効に写す。
- プリスケーラは 341 から CPU サイクルごとに 3 引き、0 以下になったら 341 を足してカウンタを進める。CPU サイクルのモードはプリスケーラを通らない。
- カウンタは 1 ずつ増え、$FF のときはラッチを入れて IRQ を出す。
- VRC4・VRC6・VRC7 が同じ仕組みを使う。

## VRC6（mapper 24・26、`Mapper/Vrc6.fs`）

出典: https://www.nesdev.org/wiki/VRC6

- mapper 24 と 26 は A0 と A1 が入れ替わっている（`Vrc6.variantFor6`）。
- `$8000` の bit3-0 が `$8000-$BFFF` の 16 KB、`$C000` の bit4-0 が `$C000-$DFFF` の 8 KB。`$E000-$FFFF` は最後の 8 KB に固定。
- `$D000`〜`$E003` が CHR のレジスタ R0〜R7。どの窓に使うかは `$B003` で決まる。
- `$B003` の bit1-0 がモード。PPU の `$0000-$1FFF` の 1 KB の窓 8 つは、モード 0 が R0〜R7、モード 1 が R0〜R3 を 2 つずつ、モード 2 と 3 が前半は R0〜R3、後半は R4 と R5 を 2 つずつ（`Vrc6.chrBank`）。
- ネームテーブルの 4 つの窓は `$B003` の bit2-0 で決まる。0・6・7 が R6 R6 R7 R7、1・5 が R4 R5 R6 R7、2・3・4 が R6 R7 R6 R7（`Vrc6.ntBank`）。
- bit5 が 1 なら、2 つずつ使う CHR の窓はレジスタの最下位 bit を PPU の A10 に置き換える。ネームテーブルは bit3-0 が 0・7 のとき A10、3・4 のとき A11、8・15 のとき 0、11・12 のとき 1 に置き換え、ほかはレジスタのまま。bit5 が 0 なら、どれもレジスタのまま。
- bit4 が 1 ならネームテーブルを CHR ROM から出す。0 なら CIRAM で、上のバンクの最下位 bit が A 面と B 面を選ぶ。
- bit7 が PRG-RAM の有効。wiki は「PRG RAM enable」とだけ書いているので、1 を有効と読んだ。
- 市販の 3 本が書くのは `$20`・`$24`・`$28`・`$2C` と、それに bit7 を立てた値だけ（wiki）。モード 0 で、順に縦・横・1 画面 A・1 画面 B になる。
- 電源を入れた直後の `$B003` の値は wiki に無い。コードは `$20`（モード 0 の縦）から始める。
- セーブは `Vrc6MirrorInt` の bit1-0 がミラー、bit3-2 が `$B003` の bit1-0、bit7-6 が `$B003` の bit5-4（bit5 は反転）。前のセーブはミラーのほかが 0 なので、モード 0 として読める（`SaveStateDto.intToVrc6Banking`）。ミラーのほかが 0 でないセーブだけ版を 25 にする（`Vrc6BankingFormatVersion`）。前の版の Core はそこを見ずにミラーを読み違えるので、版で断らせる。ほかのセーブは 24 のままで、読む側は 24 から 27 を受ける（26 と 27 は MMC5）。
- IRQ は `$F000` がラッチ、`$F001` が制御、`$F002` が IRQ を下ろす。

## VRC6 音源（`Mapper/Vrc6Audio.fs`）

出典: https://www.nesdev.org/wiki/VRC6_audio

- `$9003`: bit0 で 3 つの発振を止める。bit1 で周期を 4 bit、bit2 で 8 bit 右へずらす（bit2 が優先）。
- 矩形波の `$9000`/`$A000`: bit7 がモード（1 でデューティを無視して音量を出し続ける）、bit6-4 がデューティ、bit3-0 が音量。
- `$x001` が周期の下位 8 bit、`$x002` の bit3-0 が上位 4 bit、bit7 が有効。
- 矩形波は 16 段で、段がデューティ以下のとき音量を出す。有効を下ろすと出力は 0 になり、段の位置も戻る。
- のこぎり波の `$B000` は bit5-0 が加算の量。2 クロックに 1 回足し、7 回目で 0 に戻る（14 クロックで 1 周）。出力は上位 5 bit。有効を下ろすと 0 のまま。

## VRC7 のバンク（mapper 85、`Mapper/Vrc7.fs`）

上の「VRC7 音源」と組になる。

出典: https://www.nesdev.org/wiki/VRC7

- VRC7b は A3（`$x008`）、VRC7a は A4（`$x010`）でレジスタを分ける。コードは 2 本を OR で重ねる（`Vrc7.variantFor7`）。
- `$8000` が `$8000`、`$8010`/`$8008` が `$A000`、`$9000` が `$C000` の 8 KB で、どれも 6 bit。`$E000-$FFFF` は最後の 8 KB に固定。
- `$A000`〜`$D010` が 1 KB の CHR 8 枚。
- `$9010` と `$9030` が音源（`MapperState.applyVrc7AudioWrite`）。
- `$E000`: bit1-0 がミラー（0 が A10（縦ミラー）、1 が A11（横ミラー）、2 が 1 画面 A、3 が 1 画面 B）、bit6 が音を止める、bit7 が PRG-RAM の有効。
- IRQ は `$E008`/`$E010` がラッチ、`$F000` が制御、`$F008`/`$F010` が IRQ を下ろす（`MapperState.applyVrc7IrqWrite`）。

## VRC1（mapper 75、`Mapper/Vrc1.fs`）

出典: https://www.nesdev.org/wiki/VRC1

- `$8000`・`$A000`・`$C000` がそれぞれの 8 KB。`$E000-$FFFF` は最後の 8 KB に固定。
- `$9000`: bit0 がミラー（0 が縦、1 が横）、bit1 が `$0000` の 4 KB の CHR の上位 bit、bit2 が `$1000` の上位 bit。
- `$E000` と `$F000` が `$0000` と `$1000` の 4 KB の CHR の下位 4 bit。

## VRC3（mapper 73、`Mapper/Vrc3.fs`、`Mapper/Vrc3Irq.fs`）

出典: https://www.nesdev.org/wiki/VRC3

- `$F000` の bit2-0 が `$8000` の 16 KB。`$C000-$FFFF` は最後の 16 KB に固定。
- `$6000-$7FFF` に 8 KB の PRG-RAM があってよい。ミラーははんだで決まる。
- IRQ のラッチは 16 bit で、`$8000`・`$9000`・`$A000`・`$B000` が下から 4 bit ずつ。
- `$C000`: bit2 が 8 bit モード、bit1 が有効、bit0 が IRQ を下ろしたあとの有効。書くと IRQ を下ろし、有効が立っていれば 16 bit 全部にラッチを入れる。
- `$D000` は IRQ を下ろし、bit0 を有効に写す。カウンタは変えない。
- カウンタは有効のあいだ CPU サイクルごとに 1 増え、$FFFF から溢れたら IRQ を出してラッチを入れる。8 bit モードでは下位 8 bit だけが進み、溢れたら下位 8 bit だけを入れ直す。

## Irem G-101（mapper 32、`Mapper/Mapper32.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_032

- `$8000-$8FFF` の 5 bit が `$8000` か `$C000` の 8 KB、`$A000-$AFFF` の 5 bit が `$A000` の 8 KB。
- `$9000-$9FFF`: bit0 がミラー（0 が縦、1 が横）、bit1 が PRG モード。モード 0 は `$C000` が最後から 2 つ目、モード 1 は `$8000` が最後から 2 つ目。`$E000` はどちらも最後。
- `$B000`〜`$B007` が 1 KB の CHR 8 枚。

## Taito TC0190（mapper 33、`Mapper/Mapper33.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_033

- レジスタは `$8000-$BFFF` で、番地のマスクは $A003。
- `$8000`: bit6 がミラー（0 が縦、1 が横）、bit5-0 が `$8000` の 8 KB。`$8001` の bit5-0 が `$A000` の 8 KB。
- `$8002`/`$8003` が 2 KB の CHR 2 枚、`$A000`〜`$A003` が 1 KB の CHR 4 枚。
- `$C000` は最後から 2 つ目、`$E000` は最後の 8 KB に固定。

## Taito TC0690 のバンク（mapper 48、`Mapper/Mapper48.fs`）

上の「Taito TC0690」を広げる。

出典: https://www.nesdev.org/wiki/INES_Mapper_048

- レジスタのマスクは $E003。
- `$8000`/`$8001` が `$8000`/`$A000` の 8 KB、`$8002`/`$8003` が 2 KB の CHR、`$A000`〜`$A003` が 1 KB の CHR。並びは `Mapper33` と同じものを使う。
- `$E000` の bit6 がミラー（0 が縦、1 が横）。

## NINA-001（mapper 34、`Mapper/Mapper34.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_034

- `$7FFD` が 32 KB の PRG、`$7FFE` が `$0000` の 4 KB の CHR（4 bit）、`$7FFF` が `$1000` の 4 KB の CHR（4 bit）。
- `$6000-$7FFF` に 8 KB の PRG-RAM。`MapperState.prgRamEnabled` は有効にしている。

## BNROM（mapper 34、`Mapper/Mapper34.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_034

- 同じ番号に NINA-001 と BNROM の 2 つの基板がある。NES 2.0 の submapper は 1 が NINA-001、2 が BNROM。submapper が無ければ、CHR が 8 KB 以下のものを BNROM にする（`isBnrom`）。
- `$8000-$FFFF` への書き込みで 32 KB の PRG を選ぶ。CHR は 8 KB で切り替えず、ミラーはヘッダのまま。PRG-RAM は、NES 2.0 のヘッダが大きさを書いているときだけ付ける（`INes.declaredNes2PrgRam`）。
- バスの衝突があるので、書いた値とその番地の ROM の値の AND をバンクにする（`writeBnrom`）。

## Irem H3001 のバンク（mapper 65、`Mapper/Mapper65.fs`）

上の「Irem H3001」を広げる。

出典: https://www.nesdev.org/wiki/INES_Mapper_065

- `$8000` と `$A000` がそれぞれの 8 KB。電源投入時は `$8000` が $00、`$A000` が $01。
- `$B000`〜`$B007` が 1 KB の CHR 8 枚。
- `$9001` の bit7 がミラー。0 が縦、1 が横（bit6 が 0 のとき）。

## GxROM と mapper 140（mapper 66・140、`Mapper/Mapper66.fs`）

出典: https://www.nesdev.org/wiki/GxROM 、https://www.nesdev.org/wiki/INES_Mapper_140

- GxROM は `$8000-$FFFF` の `xxPP xxCC`。bit5-4 が 32 KB の PRG、bit1-0 が 8 KB の CHR。ミラーははんだで決まる。
- mapper 140 はレジスタが `$6000-$7FFF` に下りた版で、`..PP CCCC`。bit5-4 が 32 KB の PRG、bit3-0 が 8 KB の CHR。`MapperState.applyRegBand6000Write` が書く。

## Sunsoft-3 のバンク（mapper 67、`Mapper/Mapper67.fs`）

上の「Sunsoft-3」を広げる。

出典: https://www.nesdev.org/wiki/INES_Mapper_067

- レジスタのマスクは $F800。
- `$8800`・`$9800`・`$A800`・`$B800` が `$0000`・`$0800`・`$1000`・`$1800` の 2 KB の CHR。
- `$E800` がミラー（0 が縦、1 が横、2 が 1 画面 A、3 が 1 画面 B）。
- `$F800` の bit3-0 が `$8000` の 16 KB。`$C000-$FFFF` は最後の 16 KB に固定。

## Sunsoft-4（mapper 68、`Mapper/Mapper68.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_068

- `$8000`・`$9000`・`$A000`・`$B000` が `$0000`・`$0800`・`$1000`・`$1800` の 2 KB の CHR。
- `$C000` と `$D000` はネームテーブルに使う 1 KB の CHR-ROM。bit6-0 だけを使い、bit7 は 1 とみなす（後ろの 128 KB）。
- `$E000`: bit4 が 1 ならネームテーブルを CHR-ROM から読む。bit1-0 がミラー（0 が縦、1 が横、2 が 1 画面 0、3 が 1 画面 1）。
- `$F000`: bit3-0 が `$8000` の 16 KB、bit4 が PRG-RAM の有効。`$C000-$FFFF` は最後の 16 KB に固定。

## Sunsoft FME-7 のバンク（mapper 69、`Mapper/Fme7.fs`）

上の「Sunsoft FME-7」を広げる。

出典: https://www.nesdev.org/wiki/Sunsoft_FME-7

- `$8000-$9FFF` の bit3-0 がコマンド、`$A000-$BFFF` の書き込みでコマンドを実行する。
- コマンド $0〜$7 が 1 KB の CHR 8 枚。
- コマンド $8 は `$6000-$7FFF`: bit7 が RAM の有効、bit6 が RAM（1）か ROM（0）、bit5-0 がバンク。
- コマンド $9〜$B が `$8000`・`$A000`・`$C000` の 8 KB。FME-7 は 6 bit。`$E000-$FFFF` は最後の 8 KB に固定。
- コマンド $C がミラー。0 が A10（縦ミラー）、1 が A11（横ミラー）、2 が 1 画面 A、3 が 1 画面 B。

## Bandai 74161（mapper 70・152、`Mapper/Mapper70.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_070 、https://www.nesdev.org/wiki/INES_Mapper_152

- mapper 70 は `$8000-$FFFF` の `PPPP CCCC`。上の 4 bit が `$8000` の 16 KB、下の 4 bit が 8 KB の CHR。`$C000` は最後の 16 KB に固定。
- mapper 152 は `MPPP CCCC`。M が 1 画面ミラー（0 が A、1 が B）、PPP が 16 KB の PRG。

## Camerica（mapper 71、`Mapper/Mapper71.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_071

- `$C000-$FFFF` に書いた bit3-0 が `$8000` の 16 KB。`$C000-$FFFF` は最後の 16 KB に固定。
- バスの衝突は無い。

## Jaleco JF-17 と JF-19（mapper 72・92、`Mapper/Mapper72.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_072 、https://www.nesdev.org/wiki/INES_Mapper_092

- bit7 が PRG、bit6 が CHR を読み込む合図。合図が 0 から 1 に変わったときに下位 4 bit を取り込む（'174 のクロックの立ち上がり）。コードは前の書き込みの bit7・bit6 を覚えて比べる。
- mapper 72 は `$8000` が切り替える 16 KB、`$C000` が最後の 16 KB に固定。CHR は 8 KB。
- mapper 92 は PRG の並びだけが違う。`$8000` が最初の 16 KB、`$C000` が切り替える 16 KB（`cpuReadJf19`）。

## Namcot 3446（mapper 76、`Mapper/Mapper76.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_076

- R2〜R5 が `$0000`・`$0800`・`$1000`・`$1800` の 2 KB の CHR。
- R6 が `$8000`、R7 が `$A000` の 8 KB。`$C000` と `$E000` は最後から 2 つ目と最後に固定。

## Irem LROG017（mapper 77、`Mapper/Mapper77.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_077

- `$8000-$FFFF` の `CCCC PPPP`。下の 4 bit が 32 KB の PRG、上の 4 bit が `$0000` の 2 KB の CHR-ROM。
- `$0800-$1FFF` は CHR-RAM に固定。wiki は `$0800-$2FFF` に 10 KB の RAM を用意すればよいと書いている。コードは CHR-ROM の後ろに RAM を置き、`$0800-$1FFF` とネームテーブル 2 枚に使う。

## Irem 74HC161/32（mapper 78、`Mapper/Mapper78.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_078 、https://www.nesdev.org/wiki/NES_2.0_submappers 、ゲームの CRC は nes20db

- `$8000-$FFFF` の `CCCC MPPP`。bit7-4 が 8 KB の CHR、bit3 がミラー、bit2-0 が `$8000` の 16 KB。`$C000` は最後の 16 KB に固定。
- ミラーの bit の意味は基板で違う。submapper 3（Holy Diver）は 0 が横、1 が縦。submapper 1（宇宙船コスモキャリア）は 1 画面ミラーで、0 が A、1 が B。
- iNES 1.0 のヘッダには submapper が無い。宇宙船コスモキャリアは原作と英訳版の CRC で見分けて submapper 1 にする（`HeaderOverride.fs`）。NES 2.0 のヘッダに書いてある submapper は変えない。
- submapper が 0・2・指定なしのときは submapper 3 と同じに動かす。

## Taito X1-005（mapper 80・207、`Mapper/Mapper80.fs`）

出典: https://www.nesdev.org/wiki/Taito_X1-005 （INES_Mapper_080 から転送される）、https://www.nesdev.org/wiki/INES_Mapper_207

- `$7EF0`/`$7EF1` が `$0000`/`$0800` の 2 KB、`$7EF2`〜`$7EF5` が 1 KB の CHR。
- `$7EF6` の bit0 がミラー。0 が A11（横ミラー）、1 が A10（縦ミラー）。
- `$7EF8`（`$7EF9` は写し）に $A3 を書いたときだけ内部 RAM を読み書きできる。
- `$7EFA`・`$7EFC`・`$7EFE` が `$8000`・`$A000`・`$C000` の 8 KB（1 つ後ろの番地は写し）。`$E000-$FFFF` は最後の 8 KB に固定。
- 内部 RAM は `$7F00-$7F7F` の 128 バイトで、`$7F80-$7FFF` はその写し。コードは番地の下位 7 bit で引く（`Mapper80.ramIndex`）。
- mapper 207 は `$7EF0`/`$7EF1` の bit7 でネームテーブルの A / B を選び、`$7EF6` を使わない（`Mapper80.alternateNtSources`、`Bus.fs`）。

仕様に無い値:

- 内部 RAM を開けていないときの読み出し。wiki に記述が無い。この実装は $FF を返す。

## Taito X1-017（mapper 82、`Mapper/Mapper82.fs`）

出典: https://www.nesdev.org/wiki/Taito_X1-017 （INES_Mapper_082 から転送される）

- `$7EF0`/`$7EF1` が 2 KB の CHR（bit0 を無視）、`$7EF2`〜`$7EF5` が 1 KB の CHR。
- `$7EF6`: bit0 がミラー（0 が A11、1 が A10）、bit1 が CHR の A12 反転（2 KB と 1 KB の側を入れ替える）。
- `$7EF7` に $CA で `$6000-$67FF`、`$7EF8` に $69 で `$6800-$6FFF`、`$7EF9` に $84 で `$7000-$73FF` を開ける。ほかの値は閉じる。
- `$7EFA`・`$7EFB`・`$7EFC` が `$8000`・`$A000`・`$C000` の 8 KB。mapper 82 の図では bit2〜bit5 が PRG A13〜A16 なので、コードは 2 つ右へずらす。`$E000-$FFFF` は最後の 8 KB に固定。

## Jaleco JF-13（mapper 86、`Mapper/Mapper86.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_086

- `$6000-$6FFF` の `.CPP ..CC`。bit5-4 が 32 KB の PRG、bit6 と bit1-0 が 8 KB の CHR。コードは bit6 を CHR のバンクの bit2 にする（この並べ方は図からの読み取り）。
- レジスタが `$6000-$7FFF` にあるので、バスの衝突は無い。

## Jaleco JF-xx（mapper 87、`Mapper/Mapper87.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_087

- `$6000-$7FFF` で 8 KB の CHR を選ぶ。bit0 が CHR の上位、bit1 が下位で、並びが逆。
- PRG は切り替えない。バスの衝突は無い。

## Namco 108（mapper 206、`Mapper/Mapper206.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_206

- `$8000`（偶数）の bit2-0 で R0〜R7 を選び、`$8001`（奇数）で書く。上の 5 bit に制御の bit は無く、PRG・CHR のモードは無い。
- R0・R1 は `$0000`・`$0800` の 2 KB（下位 bit を無視）、R2〜R5 は `$1000`〜`$1C00` の 1 KB、R6・R7 は `$8000`・`$A000` の 8 KB。後ろの 2 つの 8 KB は固定。
- ミラーは基板で決まる。IRQ と PRG-RAM は無い。
- mapper 88・95・154・76 はこの変形（同じページに並ぶ）。

## Namco 108 の CHR を 128 KB にした版（mapper 88・154、`Mapper/Mapper88.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_088 、https://www.nesdev.org/wiki/INES_Mapper_154

- PPU の A12 を CHR-ROM の A16 につなぐ。`$0000-$0FFF` は前の 64 KB、`$1000-$1FFF` は後ろの 64 KB だけを指す。wiki のとおり R2〜R5 に $40 を OR する。
- mapper 154 は mapper 88 に 1 画面ミラーを足したもの。`$8000-$FFFF` のどの書き込みでも bit6 が効き、0 が A、1 が B（`MapperState.cpuWrite` の Namcot3453）。

## Namcot 3425（mapper 95、`Mapper/Mapper95.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_095

- CHR の A15（バンクの bit5）が CIRAM の A10 を直に動かす。R0 が `$2000-$27FF`、R1 が `$2800-$2FFF` のネームテーブルを選ぶ。
- ほかのレジスタは Namco 108 と同じ。

## Sunsoft-2（mapper 89、`Mapper/Mapper89.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_089

- `$8000-$FFFF` の `CPPP MCCC`。bit6-4 が `$8000` の 16 KB、bit3 が 1 画面ミラー（0 が A、1 が B）。bit7 と bit2-0 で 8 KB の CHR を選び、コードは bit7 を CHR の bit3 にする。
- `$C000` は最後の 16 KB に固定。

## Sunsoft-2（mapper 93、`Mapper/Mapper93.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_093

- `$8000-$FFFF` の `.PPP ...E`。bit6-4 が `$8000` の 16 KB、bit0 が CHR-RAM の有効。
- 最後の 16 KB は固定。

## おえかきキッズ（mapper 96、`Mapper/Mapper96.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_096

- `$8000-$FFFF` の `xxxx xCPP`。bit1-0 が 32 KB の PRG、bit2 が 16 KB の外側の CHR。
- PPU の番地が `$0xxx`・`$1xxx`・`$3xxx` から `$2xxx` に移ったとき、A9-A8 を内側のバンクとして取り込む（`Mapper96.notifyAddress`）。
- `$1000-$1FFF` は 3 番か 7 番の 4 KB だけ（外側 | 3）。
- CHR-RAM は 32 KB。

## Irem TAM-S1（mapper 97、`Mapper/Mapper97.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_097

- `$8000-$BFFF` が最後の 16 KB に固定、`$C000-$FFFF` を切り替える。
- バスの衝突は無い。

仕様に無い値:

- 電源投入時の `$C000` のバンク。wiki に無い。この実装は最後のバンク（`PrgBank = -1`）から始める。

## Sunsoft-1（mapper 184、`Mapper/Mapper184.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_184

- `$6000-$7FFF` の `.1HH .LLL`。bit2-0 が `$0000` の 4 KB、bit5-4 が `$1000` の 4 KB で、こちらは 4〜7 番だけ。コードは 4 を OR する。
- `MapperState.applyRegBand6000Write` が書く。

## Namco 175 と 340（mapper 210、`Mapper/Mapper210.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_210

- submapper 1 が Namco 175、2 が Namco 340。コードは submapper 2 だけを 340 にし、ほかは 175 として扱う。
- `$8000-$BFFF` は `$800` ごとに 1 KB の CHR を 8 枚。
- `$C000` の bit0 が PRG-RAM の有効（175 だけ）。
- `$E000` の bit5-0 が `$8000`、`$E800` が `$A000`、`$F000` が `$C000` の 8 KB。`$E000-$FFFF` は最後の 8 KB に固定。
- 340 は `$E000` の bit7-6 がミラー（0 が 1 画面 A、1 が縦、2 が 1 画面 B、3 が横）。175 はミラーが基板で決まる。

## INL-NSF（mapper 31、`Mapper/Mapper31.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_031

- `$5000-$5FFF` のどこに書いても、アドレスの下 3 ビットが `$8000` から 4 KB ずつの窓の番号になる（NSF の `$5FF8`〜`$5FFF` と同じ並び）。
- 電源投入時に決まっているのは `$F000-$FFFF` が最後の 4 KB であることだけ。ほかの窓は 0 番にしている。
- バンク番号は ROM の大きさで折り返す。CHR は RAM 8 KB、ミラーはヘッダのまま。

## Camerica BF9096（mapper 232、`Mapper/Mapper232.fs`）

出典: https://www.nesdev.org/wiki/INES_Mapper_232

- `$8000-$BFFF` に書いた bit4-3 が 64 KB のブロック、`$C000-$FFFF` に書いた bit1-0 がブロックの中の 16 KB。
- `$8000-$BFFF` が選んだ 16 KB、`$C000-$FFFF` はブロックの 3 番に固定。

## NSF（`Mapper/MapperNsf.fs`、`Cartridge/Nsf.fs`）

出典: https://www.nesdev.org/wiki/NSF

- `$5FF8`〜`$5FFF` が `$8000-$8FFF` から `$F000-$FFFF` までの 4 KB を 1 つずつ選ぶ。
- ヘッダの $070〜$077 が最初のバンク。どれかが 0 でなければバンクを切り替える曲。
- バンクを切り替える曲は、ロードアドレスの下位 12 bit（`& $0FFF`）だけ先頭を空けてから曲のデータを置く。バンク N はそこから N × $1000 バイト目。
- ヘッダの $07B が拡張音源: bit0 が VRC6、bit1 が VRC7、bit4 が Namco 163、bit5 が Sunsoft 5B（`MapperNsf.chipsFor`）。bit2 の FDS と bit3 の MMC5 は読まない。

## iNES のヘッダ（`Cartridge/INes.fs`、`Cartridge/Cartridge.fs`）

出典: https://www.nesdev.org/wiki/INES

- 頭の 4 バイト `$4E $45 $53 $1A`（"NES" と MS-DOS の EOF）。違えば `InvalidMagic`。ヘッダは 16 バイト（`HeaderSize`）。
- byte 4 が PRG ROM の 16 KB 単位の数、byte 5 が CHR ROM の 8 KB 単位の数。byte 5 が 0 なら CHR RAM の基板なので、`ChrRom` を空にする。
- NES 2.0 では byte 11 が CHR RAM の大きさ（`INes.chrRamSize`）。下位 4 bit が CHR RAM、上位 4 bit が電池で残る CHR RAM で、どちらも 64 << n バイト。0 は「無し」。下位が 0 なら上位を使う。出典: https://www.nesdev.org/wiki/NES_2.0 
- 大きさを 8 KB〜256 KB に収めるのと、byte 11 が 0 のときに 8 KB にするのは、仕様には無い。PPU のパターンの窓が 8 KB なのと、壊れたヘッダで大きな配列を作らないために置いた。mapper 13（16 KB）と 96（32 KB）は byte 11 を見ない。
- byte 6 の bit0 がミラー。0 は縦に並べる（横ミラー、`Horizontal`）、1 は横に並べる（縦ミラー、`Vertical`）。
- byte 6 の bit1 がバッテリ（`HasBattery`）、bit2 がトレーナ（`HasTrainer`）。
- トレーナは 512 バイト（`TrainerSize`）で、ヘッダのあと、PRG の前に置かれる。PRG の読み始めをその分ずらす。
- マッパー番号は byte 6 の上位 4 bit が下位、byte 7 の上位 4 bit が上位。
- byte 7 の bit2-3 が 0 でなく、NES 2.0 でもないとき、または 0 でも byte 12〜15 に 0 でない値があるときは、古い道具が書いた文字（"DiskDude!" など）とみなし、マッパー番号の上位 4 bit を捨てる。wiki は、末尾が 0 でなく NES 2.0 の印も無いなら上位 4 bit を捨てるか読み込みを断るよう書いている。捨てるほうを採った。

仕様に無い値:

- iNES 1.0 のヘッダのときの PRG RAM の大きさ。この実装は byte 8 を読まず、mapper 5 は 64 KB、BNROM と PRG が 48 KB の mapper 0 は無し、それ以外は 8 KB に決めている。NES 2.0 のときは「WRAM の有無」の節。wiki の byte 8（8 KB 単位、0 なら 8 KB）は、wiki 自身が広く使われていないと書いている。
- mapper 153 の PRG RAM を $FF で埋めて始める。ほかは 0。
- PRG ROM のバンク数が 0 の ROM は `EmptyPrgRom` で断る。バンク数は byte 4 に、NES 2.0 なら byte 9 の下位 4 bit を上位として足した値。PRG の無いカートリッジは起動のベクタを読めない。IPS・BPS を当てた結果がこの形になるときも当てない（`SoftPatch.applyRom` の `EmptyPrg`）。
- mapper 72・78・92 で CHR ROM のバンク数（byte 5、NES 2.0 なら byte 9 の上位 4 bit を上位として足した値）が 0 の ROM は、マシンを作る前に `ChrRomRequired` で断る（`Mapper.needsChrRom`）。どれも CHR ROM の基板で、CHR のバンクを CHR ROM の長さで割る。

## NES 2.0 のヘッダ（`Cartridge/INes.fs`、`Emulator/NesMachine.fs`）

出典: https://www.nesdev.org/wiki/NES_2.0

- NES 2.0 かどうかは byte 7 の bit2 が 0、bit3 が 1（`(header[7] & $0C) = $08`）で見分ける。
- byte 8 の下位 4 bit がマッパー番号の bit 8〜11、上位 4 bit が submapper。NES 2.0 でないときは submapper を持たない（`None`）。
- byte 9 の下位 4 bit が PRG ROM の大きさの上位、上位 4 bit が CHR ROM の大きさの上位。上位が $0〜$E なら、byte 4 / 5 と合わせて 16 KB / 8 KB 単位の数になる。
- 上位が $F のときは指数と係数の書き方（2^E × (MM × 2 + 1) バイト）になる。この実装はこれを読まず、`UnsupportedFormat` で断る。
- byte 15 の Default Expansion Device で、最初からつなぐ周辺機器を決める（`INes.defaultExpansion`、`NesMachine.loadRomBytes`）。$08（`$4017` の Zapper）と $09（Zapper 2 つ）は Zapper、$0F（NES の Vaus）は `$4017` のパドル、$10（Famicom の Vaus）は拡張端子のパドル、$23（Family BASIC Keyboard とデータレコーダ）はキーボード。上の「周辺機器を挿す ROM」の節の、ヘッダから決める側を足すもの。

仕様に無い値:

- $09（Zapper 2 つ）でも Zapper は 1 つだけつなぐ。

## 標準コントローラ（`Input/Controller.fs`、`Input/NesButton.fs`）

出典: https://www.nesdev.org/wiki/Standard_controller

- ボタンの並び: bit0 から A、B、Select、Start、上、下、左、右（`NesButton.bit`）。
- `$4016` に書いた値の bit0 が strobe。1 のあいだシフトレジスタは読み込み直しを続け、読むたびに A の状態を返す。0 に戻すと読み込み直しが止まる。
- 8 回読んだあとは 1 を返す。wiki は、純正のコントローラは 1、他社製は違う値のこともあると書いている。

出典: https://www.nesdev.org/wiki/Controller_reading

- `$4016` は 1P の端子、`$4017` は 2P の端子を読み、1 回の読み出しで 1 bit 進む。

## 入力の線（`Bus/Bus.fs` の `$4016` / `$4017`）

出典: https://www.nesdev.org/wiki/Input_devices

- `$4016` に書いた値の下位 3 bit（OUT0〜OUT2）が出力の端子。コントローラの端子へは OUT0、拡張端子へは OUT0〜OUT2 が出る。この実装は `$4016` の書き込みを、両方のコントローラと、つないだ周辺機器のすべてに渡す。
- 読み出しで使うのは D0〜D4 まで。各機器の bit を OR して `&&& 0x1F` で切る。

## ハイパーショット（`Input/HyperShot.fs`）

出典: https://www.nesdev.org/wiki/Konami_Hyper_Shot

- `$4016` の書き込み: bit1 が 0 で 1P のボタンを有効、bit2 が 0 で 2P のボタンを有効（どちらも 0 で有効）。
- `$4017` の読み出し（bit の位置はページの図による）: bit1 が 1P の RUN、bit2 が 1P の JUMP、bit3 が 2P の RUN、bit4 が 2P の JUMP。
- 有効の bit が立っている（無効の）プレイヤーの RUN / JUMP は常に 0。
- 使うゲームはハイパーオリンピックとハイパースポーツ。上の「周辺機器を挿す ROM」の表の Hyper Olympic がこれ。

仕様に無い値:

- 押したときに 1 を返す。wiki は押したときの値が 1 か 0 かを書いていない。
- 電源を入れたときは 1P も 2P も有効。

## NSF（`Cartridge/Nsf.fs`）

出典: https://www.nesdev.org/wiki/NSF

- 頭の 5 バイトが `'N' 'E' 'S' 'M' $1A`。ヘッダは $80 バイトで、そのあとに曲のプログラムが続く。
- $005 が版、$006 が曲の数、$007 が最初に鳴らす曲（1 から数える）。
- $008 / $00A / $00C が load / init / play の番地（下位、上位の順）。どれも $8000〜$FFFF。
- $00E / $02E / $04E が曲名・作者・著作権者。どれも 32 バイトで、0 で終わる。
- $06E が NTSC の play の間隔（1/1000000 秒単位）。
- $070〜$077 がバンク切り替えの初期値。どれかが 0 でなければバンク切り替えを使う。全部 0 なら、$080 からのデータを load の番地からつなげて置く。
- バンク切り替えを使うときは、load の番地を $0FFF と AND した数だけ、ROM の頭に埋めを入れる。
- $07A が PAL / NTSC、$07B が拡張音源の bit。

仕様に無い値:

- $06E が 0 のときの間隔 16639（`DefaultNtscSpeedMicros`）。wiki は 0 のときを書いていない。16639 は wiki が実際の NTSC のフレームの間隔（約 60.099 Hz）として挙げる値。元の仕様が勧める値は 16666。
- $007 が 0 のときは 1 曲目にする。
- バンク切り替えを使わないときのバンクの並び 0〜7。wiki は書いていない。
- `$6000-$7FFF` の 8 KB の RAM と、内部のマッパー番号 `MapperId = 0x1000`。

## SHA-256（`Sha256.fs`）

出典: FIPS 180-4 https://csrc.nist.gov/pubs/fips/180-4/upd1/final

- 64 個の定数、初めの値、詰めもの、1 ブロックの計算は、どれもこの規格のとおり。
- 使うのは、JS に焼いた版のセーブステートだけ。.NET では標準の `SHA256` を使う（`SaveState.hashRom`）。PRG ROM と CHR ROM をつないだものの値で、同じ ROM のセーブかどうかを見分ける。
- 試験では、.NET の標準の答えと比べる（`Sha256Tests`）。

## 試験 ROM の書庫を広げる（`.github/scripts/ci/lzma.fsx`、`seven-zip.fsx`）

CI が試験 ROM の書庫を開くためだけに使い、パッケージには入らない。

この台本を書いたときに、形式の文書やほかの実装のコードを開いた記録は無い。何をもとに書いたかは確かめられていない。書いたあと、2026-12-28 に、公開されている LZMA と 7z の形式の文書と照らし、食い違いが無いことを確かめた。ほかの実装のコードとは比べていない。

照らした文書:

- LZMA: LZMA SDK の「LZMA specification」 https://www.7-zip.org/a/lzma-specification.7z
- LZMA2 の塊の並びと、制御のバイトの意味: https://en.wikipedia.org/wiki/Lempel%E2%80%93Ziv%E2%80%93Markov_chain_algorithm の「LZMA2 format」。辞書の大きさの書き方は LZMA specification と https://tukaani.org/xz/xz-file-format.txt の 5.3.1
- 7z の入れ物: LZMA SDK https://www.7-zip.org/sdk.html の `DOC/7zFormat.txt`

形式の文書より狭くしている所:

- 読むのは、LZMA か LZMA2 の 1 つだけで固めた書庫。ほかの方式や、方式を重ねた書庫は断る。
- LZMA は、広げた大きさまで読んだら終わる。終わりの印と、最後に残る値が 0 かどうかは見ない。展開したデータの CRC が書庫に記録されていれば、その値と照合する。記録が無ければ、展開した結果が壊れていても気づかないことがある。書庫そのものは、開く前に SHA-256 で確かめる（`fetch-test-roms.fsx`）。

## 速くするための作り

速さのための作りは、仕様が決める「外から見えること」を変えずに、見えない間の仕事をまとめるか省くもの。どれも、まとめない道を残しておき、2 つの道の画・音・状態が同じになることを試験で比べる。特定の ROM のための条件は入れない。

### 命令をまとめて回す（`Cpu/QuietCpu.fs`）

- もとにした制約: CPU が PPU や APU の状態に触れるのは、レジスタの読み書きと割り込みだけ（「CPU のメモリマップと open bus」と「割り込み」の節）。RAM と PRG ROM だけで済む命令が続く間は、PPU と APU を進めるのを後に回しても違いは見えない。
- もとにしたコード: PPU と APU を後回しにして追いつかせる仕組み（`Bus.fs` の `Lag`・`LagLimit`）が先にあった。その余りの中で、レジスタをローカル変数に置いたまま命令を続ける道を足した。
- そのあと、番地の形と命令の種類の 2 段の分岐を、命令コード 1 段の分岐に開いた。カセットの RAM の読み書きも同じ道に乗せた。
- 比べる試験: `QuietCpuTests` が、でたらめなプログラムを 1 命令ずつ回した結果と比べる。

### 同じ行を描き直さない・まとめて描く（`Ppu/PpuBus.fs`、`Ppu/PpuBgLineDotnet.fs`、`Ppu/Ppu.fs`）

- もとにした制約: 背景の 1 行の画は、ネームテーブルと属性、選ばれているパターン、パレット、スクロール、`$2000` と `$2001` で決まる（「パターンテーブルと属性テーブル」「スクロールのレジスタ」「PPU のレジスタ」の節）。どれも前のコマと同じなら、画も同じになる。
- 前のコマと同じ行は塗り直さない。次に、行の控えを横 64 マス（ネームテーブル 2 枚分）に広げ、書き込みのあったマスだけ取り直すようにした。横のスクロールは 2 枚の中を回るので、ずれても控えが使える。
- MMC2 と MMC4 は、決まったタイルを読むとバンクが切り替わる（「MMC2」「MMC4」の節）。切り替えが起きるのはタイル `$FD` と `$FE` だけなので、行をその所で区切り、間はまとめて読む。
- 比べる試験: `KeptLinesTests` が全部塗り直した画と、`SkippedLinesTests` が 1 ドットずつ描いた画と状態に比べる。

### 音をまとめて進める（`Apu/Apu.fs`、`Apu/DmcChannel.fs`）

- もとにした制約: 1 つの出力サンプルは、その間の CPU サイクルごとの値の平均。レジスタの書き込みとフレームカウンタを除けば、チャンネルの高さが変わるのはタイマーが一周したときだけで、その間は同じ値が続く（「矩形波」「三角波」「ノイズ」「DMC」の節）。
- サンプルの境目を先に出し（`planBins`）、チャンネルを長い区間で 1 回だけ回して、サンプルごとの箱に整数で足し込む。整数なので、足す順が変わっても値は同じ。
- 次に、高さが変わった所にだけ差を書き、最後に 1 周だけ積み上げる形にした（`writeSpan`）。ノイズが鳴っている間は、三角波・ノイズ・DMC を前の形で足し込む。
- DMC は 1 バイトを 8 bit に分けて鳴らす。CPU から見えるのは次のバイトを読むときだけなので、そこまで待つ（`DmcChannel.nextReload`）。
- 比べる試験: `ApuAdvanceTests` が、1 サイクルずつ進めた状態と比べる。
