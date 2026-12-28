module FsNes.Core.Tests.Unit.Mapper.Mapper4Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 各 8KB バンクの先頭にバンク番号を書いた PRG-ROM（64KB = 8 バンク）の MMC3 カートリッジ
let private mkCart () =
    let prg = Array.zeroCreate<byte> (8 * 0x2000)

    for b in 0..7 do
        prg.[b * 0x2000] <- byte b

    { Header =
        { Mapper = 4
          PrgBanks = 4
          ChrBanks = 8
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (8 * 0x2000)
      PrgRam = Array.zeroCreate<byte> 8192 }

// バンクレジスタ reg に value を設定（bankSelect のモードビットは modeBits で指定）
let private setBank (state: Mapper4.State) (modeBits: int) (reg: int) (value: int) =
    let s = Mapper4.write state 0x8000us (byte (modeBits ||| reg))
    Mapper4.write s 0x8001us (byte value)

[<Fact>]
let ``MMC3 PRG mode 0: $8000=R6、$A000=R7、$C000=最後から2番目、$E000=最後`` () =
    let cart = mkCart ()
    let s1 = setBank Mapper4.initial 0x00 6 2 // R6 = 2
    let state = setBank s1 0x00 7 3 // R7 = 3
    Mapper4.cpuRead state cart 0x8000us |> should equal 2uy
    Mapper4.cpuRead state cart 0xA000us |> should equal 3uy
    Mapper4.cpuRead state cart 0xC000us |> should equal 6uy // second-last (8 バンク → 6)
    Mapper4.cpuRead state cart 0xE000us |> should equal 7uy // last

[<Fact>]
let ``MMC3 PRG mode 1: $8000=最後から2番目、$C000=R6`` () =
    let cart = mkCart ()
    let state = setBank Mapper4.initial 0x40 6 2 // prgMode1 + R6 = 2
    Mapper4.cpuRead state cart 0x8000us |> should equal 6uy // second-last 固定
    Mapper4.cpuRead state cart 0xC000us |> should equal 2uy // R6 切替
    Mapper4.cpuRead state cart 0xE000us |> should equal 7uy // last 固定

[<Fact>]
let ``MMC3 CHR mode 0: R0/R1 は $0000 で 2KB、R2-R5 は $1000 で 1KB`` () =
    let mutable s = Mapper4.initial

    for reg, v in [ 0, 2; 1, 4; 2, 6; 3, 8; 4, 10; 5, 12 ] do
        s <- setBank s 0x00 reg v

    let offsets = Mapper4.chrBankOffsets s
    // R0=2 → 2KB（1KB スロット 2,3）, R1=4 → スロット 4,5
    offsets
    |> should equal [| 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x2000; 0x2800; 0x3000 |]

[<Fact>]
let ``MMC3 CHR mode 1 は $0000 と $1000 の半分を入れ替える`` () =
    let mutable s = Mapper4.initial

    for reg, v in [ 0, 2; 1, 4; 2, 6; 3, 8; 4, 10; 5, 12 ] do
        s <- setBank s 0x80 reg v // CHR モード 1（bit7）

    let offsets = Mapper4.chrBankOffsets s
    // 前半 4 スロット = R2-R5（1KB）、後半 = R0/R1（2KB）
    offsets
    |> should equal [| 0x1800; 0x2000; 0x2800; 0x3000; 0x800; 0xC00; 0x1000; 0x1400 |]

[<Fact>]
let ``MMC3 $A000 はミラーリングを設定する`` () =
    let h = Mapper4.write Mapper4.initial 0xA000us 1uy
    Mapper4.mirror h |> should equal Horizontal
    let v = Mapper4.write Mapper4.initial 0xA000us 0uy
    Mapper4.mirror v |> should equal Vertical

// A12 を 0→1 に 1 回立ち上げる。M2 フィルタを満たすよう、low のあいだに PPU サイクルを進める
let private rise (irq: Mmc3Irq) =
    irq.NotifyAddress 0x0000us // low
    irq.TickPpu() // M2 フィルタ（連続 low サイクル）を満たす
    irq.TickPpu()
    irq.NotifyAddress 0x1000us // high（立ち上がり）

[<Fact>]
let ``Mmc3Irq は enabled のとき latch+1 の rising edge 後に発火する`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 3uy
    irq.ScheduleReload()
    irq.Enable()
    // 1 回目は reload で counter=3、以降 3→2→1
    rise irq
    rise irq
    rise irq
    irq.Pending |> should equal false
    rise irq
    irq.Pending |> should equal true

[<Fact>]
let ``Mmc3Irq の disable はラインを acknowledge する`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 1uy
    irq.ScheduleReload()
    irq.Enable()
    rise irq // reload → 1
    rise irq // 1→0 → IRQ
    irq.Pending |> should equal true
    irq.Disable()
    irq.Pending |> should equal false

[<Fact>]
let ``Mmc3Irq は disabled のとき発火しない`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 1uy
    irq.ScheduleReload()
    rise irq
    rise irq
    rise irq
    irq.Pending |> should equal false

[<Fact>]
let ``Mmc3Irq は A12 の rising edge のみ数え、held-high な読みは数えない`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 1uy
    irq.ScheduleReload()
    irq.Enable()
    irq.NotifyAddress 0x1000us
    irq.NotifyAddress 0x1000us
    irq.NotifyAddress 0x1000us
    irq.Pending |> should equal false
    irq.NotifyAddress 0x0000us
    irq.TickPpu()
    irq.TickPpu()
    irq.NotifyAddress 0x1000us
    irq.Pending |> should equal true

[<Fact>]
let ``MMC3 prgBankOffsets は cpuRead と一致する（両 PRG モード）`` () =
    let cart = mkCart ()
    let windowBases = [| 0x8000us; 0xA000us; 0xC000us; 0xE000us |]

    for modeBits in [ 0x00; 0x40 ] do // PRG モード 0 / 1
        let s1 = setBank Mapper4.initial modeBits 6 2 // R6 = 2
        let state = setBank s1 modeBits 7 3 // R7 = 3
        let offsets = Mapper4.prgBankOffsets state cart

        for r in 0..3 do
            cart.PrgRom.[offsets.[r]]
            |> should equal (Mapper4.cpuRead state cart windowBases.[r])

[<Fact>]
let ``MMC3 R6/R7 は % numBank8 でミラーする（過大バンク番号でも範囲外にならない）`` () =
    let cart = mkCart ()
    let state = setBank Mapper4.initial 0x00 6 0x0A // R6 = 10
    Mapper4.cpuRead state cart 0x8000us |> should equal 2uy // 10 % 8 = 2

[<Fact>]
let ``MMC3 CHR R0 は 2KB 粒度＝下位ビットを無視する（奇数 R0）`` () =
    let s = setBank Mapper4.initial 0x00 0 5 // R0 = 5（奇数）・CHR モード 0
    let offsets = Mapper4.chrBankOffsets s
    offsets.[0] |> should equal 0x1000 // 4 * 0x400
    offsets.[1] |> should equal 0x1400 // 5 * 0x400（R0 の下位ビットは無視され 4,5 の連続 2KB）

[<Fact>]
let ``Mmc3Irq latch=0 は毎立ち上がりで発火する`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 0uy
    irq.ScheduleReload()
    irq.Enable()

    rise irq
    irq.Pending |> should equal true // 1 回目で発火

    irq.Disable()
    irq.Enable()
    rise irq
    irq.Pending |> should equal true

[<Fact>]
let ``Mmc3Irq ScheduleReload は途中のカウンタ値を無視して次エッジで latch へ再ロードする`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 5uy
    irq.ScheduleReload()
    irq.Enable()
    rise irq // reload → 5
    rise irq // 5→4
    (irq.Snapshot().Counter) |> should equal 4

    irq.ScheduleReload() // 途中（4）で再ロード予約
    rise irq // 4 から減算ではなく latch=5 へ再ロード
    (irq.Snapshot().Counter) |> should equal 5
    irq.Pending |> should equal false // 5≠0 ゆえ未発火

[<Fact>]
let ``Mmc3Irq M2 フィルタ: low 継続不足の立ち上がりはクロックしない`` () =
    // A12 の立ち上がりは、直前に FilterCycles 以上 low が続いたときだけ数える
    let irq = Mmc3Irq()
    irq.SetLatch 1uy
    irq.ScheduleReload()
    irq.Enable()
    rise irq // 正規の立ち上がり → counter=1
    irq.Pending |> should equal false

    // low に落として即立ち上げ（TickPpu なし＝low 継続 0）→ クロックされない。
    irq.NotifyAddress 0x0000us
    irq.NotifyAddress 0x1000us
    irq.Pending |> should equal false // counter は 1 のまま

    rise irq
    irq.Pending |> should equal true

[<Fact>]
let ``Mmc3Irq Snapshot は latch/counter/enabled/reloadPending を反映する`` () =
    let irq = Mmc3Irq()
    irq.SetLatch 7uy
    irq.ScheduleReload()

    let s0 = irq.Snapshot()
    s0.Latch |> should equal 7
    s0.Counter |> should equal 0
    s0.ReloadPending |> should equal true
    s0.Enabled |> should equal false
    s0.Pending |> should equal false

    irq.Enable()
    rise irq // reload 適用 → counter=7・reloadPending=false

    let s1 = irq.Snapshot()
    s1.Counter |> should equal 7
    s1.ReloadPending |> should equal false
    s1.Enabled |> should equal true

let private clockedIrq (old: bool) (latch: byte) =
    let irq = Mmc3Irq()
    irq.OnlyOnReachingZero <- old
    irq.SetLatch latch
    irq.ScheduleReload()
    irq.Enable()

    fun () ->
        irq.Acknowledge()
        irq.NotifyAddress 0x0000us
        irq.TickPpuMany 8
        irq.NotifyAddress 0x1000us
        irq.Pending

[<Theory>]
[<InlineData(false, true)>]
[<InlineData(true, false)>]
let ``ラッチが 0 のとき、古い版の IRQ は読み直しの 1 回だけ出る`` (old: bool, again: bool) =
    let clock = clockedIrq old 0uy
    clock () |> should equal true
    clock () |> should equal again
    clock () |> should equal again

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``ラッチが 0 でなければ、どちらの版も減って 0 になったときに IRQ が出る`` (old: bool) =
    let clock = clockedIrq old 1uy

    [ for _ in 1..5 -> clock () ]
    |> should equal [ false; true; false; true; false ]

[<Fact>]
let ``IRQ が古い版になるのは submapper 1 と 4 だけ`` () =
    [ None; Some 0; Some 1; Some 2; Some 3; Some 4 ]
    |> List.map Mapper4.irqOnlyOnReachingZero
    |> should equal [ false; false; true; false; false; true ]
