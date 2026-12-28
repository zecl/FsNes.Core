module FsNes.Core.Tests.Unit.Mapper.Mapper1Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 各 16KB バンクの先頭にバンク番号を書いた PRG-ROM を持つ MMC1 カートリッジ
let private mkCart (prgBanks: int) =
    let prg = Array.zeroCreate<byte> (prgBanks * 0x4000)

    for b in 0 .. prgBanks - 1 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 1
          PrgBanks = prgBanks
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

// 5bit 値を LSB から順に 5 回書き込んでレジスタを確定させる
let private writeReg (state: Mapper1.State) (addr: uint16) (value: int) =
    [ 0..4 ]
    |> List.fold (fun s i -> Mapper1.write s addr (byte ((value >>> i) &&& 1))) state

[<Fact>]
let ``MMC1 は 5 回の書き込み後にのみレジスタをラッチする`` () =
    // Control は初期値 0x0C のまま → bits0-1=0 = SingleScreenLower
    let partial =
        [ 0..3 ]
        |> List.fold (fun s _ -> Mapper1.write s 0x8000us 0x01uy) Mapper1.initial

    Mapper1.mirror partial |> should equal SingleScreenLower

    let latched = writeReg Mapper1.initial 0x8000us 0x03
    Mapper1.mirror latched |> should equal Horizontal

[<Fact>]
let ``MMC1 は bit7 付き書き込みで shift をリセットし PRG mode 3 を強制する`` () =
    let s1 = Mapper1.write Mapper1.initial 0x8000us 0x01uy
    let s2 = Mapper1.write s1 0x8000us 0x01uy
    let reset = Mapper1.write s2 0x8000us 0x80uy
    let afterReset = writeReg reset 0x8000us 0x00
    Mapper1.mirror afterReset |> should equal SingleScreenLower // Control bits0-1 = 0

[<Fact>]
let ``MMC1 PRG mode 3 は $8000 を切り替え last bank を $C000 に固定する`` () =
    // 初期 Control = 0x0C（モード 3）。PrgBank = 2 を設定
    let cart = mkCart 4
    let state = writeReg Mapper1.initial 0xE000us 2
    Mapper1.cpuRead state cart 0x8000us |> should equal 2uy // 切替バンク
    Mapper1.cpuRead state cart 0xC000us |> should equal 3uy // 最終バンク固定

[<Fact>]
let ``MMC1 PRG mode 2 は first bank を $8000 に固定し $C000 を切り替える`` () =
    let cart = mkCart 4
    // Control = 0x08（モード 2）に設定後、PrgBank = 2
    let s1 = writeReg Mapper1.initial 0x8000us 0x08
    let state = writeReg s1 0xE000us 2
    Mapper1.cpuRead state cart 0x8000us |> should equal 0uy // 先頭固定
    Mapper1.cpuRead state cart 0xC000us |> should equal 2uy // 切替バンク

[<Fact>]
let ``MMC1 PRG mode 0 は 32KB 全体を切り替える`` () =
    let cart = mkCart 4
    // Control = 0x00（モード 0 = 32KB 切替）、PrgBank = 2（bit0 無視で 32KB 境界）
    let s1 = writeReg Mapper1.initial 0x8000us 0x00
    let state = writeReg s1 0xE000us 2
    Mapper1.cpuRead state cart 0x8000us |> should equal 2uy
    Mapper1.cpuRead state cart 0xC000us |> should equal 3uy // 32KB 連続（バンク 2-3）

[<Fact>]
let ``MMC1 CHR 8KB mode は連続した 2 つの 4KB window をマップする`` () =
    // Control bit4 = 0（8KB）。ChrBank0 = 2（bit0 無視 → バンク 2 から 8KB）
    let s1 = writeReg Mapper1.initial 0x8000us 0x00 // Control = 0
    let state = writeReg s1 0xA000us 2 // ChrBank0 = 2
    // struct タプルは should equal (a, b) だと期待値側の型が合わないので、分けて比べる
    let struct (off0, off1) = Mapper1.chrWindows state
    off0 |> should equal 0x2000
    off1 |> should equal 0x3000

[<Fact>]
let ``MMC1 CHR 4KB mode は独立した 2 つの window をマップする`` () =
    // Control bit4 = 1（4KB×2）
    let s1 = writeReg Mapper1.initial 0x8000us 0x10 // Control = 0x10
    let s2 = writeReg s1 0xA000us 1 // ChrBank0 = 1
    let state = writeReg s2 0xC000us 3 // ChrBank1 = 3
    let struct (off0, off1) = Mapper1.chrWindows state
    off0 |> should equal 0x1000
    off1 |> should equal 0x3000

[<Theory>]
[<InlineData(0, "lower")>]
[<InlineData(1, "upper")>]
[<InlineData(2, "vertical")>]
[<InlineData(3, "horizontal")>]
let ``MMC1 は control の bit 0-1 からミラーを決める`` (ctrl: int) (expected: string) =
    let state = writeReg Mapper1.initial 0x8000us ctrl

    let actual =
        match Mapper1.mirror state with
        | SingleScreenLower -> "lower"
        | SingleScreenUpper -> "upper"
        | Vertical -> "vertical"
        | Horizontal -> "horizontal"

    actual |> should equal expected

[<Fact>]
let ``MMC1 の PRG-RAM は既定で enabled、PrgBank bit4 で disabled になる`` () =
    Mapper1.prgRamEnabled Mapper1.initial |> should equal true
    let disabled = writeReg Mapper1.initial 0xE000us 0x10 // PrgBank bit4 = 1
    Mapper1.prgRamEnabled disabled |> should equal false

// 書く順序そのものを見るので、writeReg を使わず 1 ビットずつ書く
let private writeBits (state: Mapper1.State) (addr: uint16) (bits: int list) =
    bits |> List.fold (fun s b -> Mapper1.write s addr (byte (b &&& 1))) state

[<Fact>]
let ``MMC1 シフトは LSB ファースト＝最初に書いたビットが bit0 へ来る`` () =
    let firstBitOne = writeBits Mapper1.initial 0x8000us [ 1; 0; 0; 0; 0 ]
    firstBitOne.Control |> should equal 0x01uy
    firstBitOne.ShiftCount |> should equal 0 // 確定でカウンタ 0 復帰

    let lastBitOne = writeBits Mapper1.initial 0x8000us [ 0; 0; 0; 0; 1 ]
    lastBitOne.Control |> should equal 0x10uy

[<Fact>]
let ``MMC1 前半4回は蓄積のみ・5回目で確定（ShiftReg/ShiftCount の途中状態）`` () =
    let partial = writeBits Mapper1.initial 0x8000us [ 1; 1; 1; 1 ]
    partial.ShiftCount |> should equal 4
    partial.Control |> should equal 0x0Cuy // 未確定（初期値）
    // ShiftReg は 1 が 4 個 LSB ファーストで積まれた状態（bit4..bit1）= 0b11110 = 0x1E
    partial.ShiftReg |> should equal 0x1Euy

    let latched = Mapper1.write partial 0x8000us 1uy
    latched.Control |> should equal 0x1Fuy
    latched.ShiftCount |> should equal 0
    latched.ShiftReg |> should equal 0uy

[<Fact>]
let ``MMC1 5回目の書き込みアドレス bit13-14 で対象レジスタが決まる`` () =
    // 同じ値 0x15 を各アドレスへ書くと、Control/ChrBank0/ChrBank1/PrgBank に振り分けられる。
    (writeReg Mapper1.initial 0x8000us 0x15).Control |> should equal 0x15uy // 000-
    (writeReg Mapper1.initial 0xA000us 0x15).ChrBank0 |> should equal 0x15uy // 001-
    (writeReg Mapper1.initial 0xC000us 0x15).ChrBank1 |> should equal 0x15uy // 010-
    (writeReg Mapper1.initial 0xE000us 0x15).PrgBank |> should equal 0x15uy // 011-

[<Fact>]
let ``MMC1 途中で bit7 リセットしても確定済みレジスタは保たれる`` () =
    let s1 = writeReg Mapper1.initial 0xA000us 0x1F // ChrBank0 = 0x1F
    let s2 = writeReg s1 0xE000us 0x07 // PrgBank = 0x07
    let s3 = Mapper1.write s2 0x8000us 1uy // Control 書き込み途中（1 回）
    let s4 = Mapper1.write s3 0x8000us 1uy // 2 回目
    let reset = Mapper1.write s4 0x8000us 0x80uy // bit7 リセット

    reset.ShiftReg |> should equal 0uy
    reset.ShiftCount |> should equal 0
    reset.Control |> should equal 0x0Cuy
    reset.ChrBank0 |> should equal 0x1Fuy
    reset.PrgBank |> should equal 0x07uy

[<Fact>]
let ``MMC1 PRG モード 1 はモード 0 と同じ 32KB 切替`` () =
    let cart = mkCart 4
    let s1 = writeReg Mapper1.initial 0x8000us 0x04 // Control = 0x04（PRG モード 1）
    let state = writeReg s1 0xE000us 3 // PrgBank = 3（bit0 無視 → バンク 2-3）
    Mapper1.cpuRead state cart 0x8000us |> should equal 2uy
    Mapper1.cpuRead state cart 0xC000us |> should equal 3uy

[<Fact>]
let ``MMC1 prgBankOffsets は cpuRead と一致する（全 PRG モード）`` () =
    let cart = mkCart 8
    let windowBases = [| 0x8000us; 0xA000us; 0xC000us; 0xE000us |]

    for ctrl in [ 0x00; 0x04; 0x08; 0x0C ] do // PRG モード 0/1/2/3
        let s1 = writeReg Mapper1.initial 0x8000us ctrl
        let state = writeReg s1 0xE000us 5 // PrgBank = 5

        let offsets = Mapper1.prgBankOffsets state cart

        for r in 0..3 do
            cart.PrgRom.[offsets.[r]]
            |> should equal (Mapper1.cpuRead state cart windowBases.[r])

[<Fact>]
let ``MMC1 小さい PRG-ROM ではバンク番号が % Length でミラーする`` () =
    let cart = mkCart 1
    let s1 = writeReg Mapper1.initial 0x8000us 0x08 // モード 2（$8000 固定・$C000 切替）
    let state = writeReg s1 0xE000us 0x0F // PrgBank = 15（実在は 1 バンクのみ）
    Mapper1.cpuRead state cart 0x8000us |> should equal 0uy
    Mapper1.cpuRead state cart 0xC000us |> should equal 0uy

// 512KB では ChrBank0 の bit4 が 256KB の外側のバンクを選び、固定の窓にも効く。出典: NESdev MMC1 の 512K SUROM / SXROM

[<Fact>]
let ``MMC1 512KB SUROM: ChrBank0 bit4=1 で後半 256KB(outer bank)を選ぶ`` () =
    let cart = mkCart 32 // 512KB = 32×16KB バンク
    let s1 = writeReg Mapper1.initial 0xA000us 0x10
    let state = writeReg s1 0xE000us 2
    Mapper1.cpuRead state cart 0x8000us |> should equal 18uy // 切替 = outer(16) | 2
    Mapper1.cpuRead state cart 0xC000us |> should equal 31uy // 固定 = outer(16) | 0x0F（選択 half の最終）

[<Fact>]
let ``MMC1 512KB SUROM: ChrBank0 bit4=0 で前半 256KB・$C000 は bank15 固定`` () =
    let cart = mkCart 32
    let s1 = writeReg Mapper1.initial 0xA000us 0x00
    let state = writeReg s1 0xE000us 3
    Mapper1.cpuRead state cart 0x8000us |> should equal 3uy // 切替 = bank 3
    Mapper1.cpuRead state cart 0xC000us |> should equal 15uy

[<Fact>]
let ``MMC1 512KB SUROM: mode2 の $8000 固定は outer bank の bank0`` () =
    let cart = mkCart 32
    let s1 = writeReg Mapper1.initial 0x8000us 0x08
    let s2 = writeReg s1 0xA000us 0x10
    let state = writeReg s2 0xE000us 5
    Mapper1.cpuRead state cart 0x8000us |> should equal 16uy // 固定 = outer(16) | 0
    Mapper1.cpuRead state cart 0xC000us |> should equal 21uy // 切替 = outer(16) | 5

// 続けて 2 サイクル書かれると、MMC1 は 2 回目を無視する。出典: NESdev MMC1
// CPU の RMW 命令が付ける印（IgnoreNextWrite）を、CPU を通さずに試す

/// Control を 0x00 にして 2 回だけ書いた途中の状態。
/// 初期値の 0x0C のままだと、bit7 のリセットが起きても Control が変わらず見分けられない
let private midShiftState () =
    let zeroCtrl = writeReg Mapper1.initial 0x8000us 0x00 // Control = 0x00
    writeBits zeroCtrl 0x8000us [ 1; 1 ] // ShiftCount = 2 / ShiftReg = 0x18

[<Fact>]
let ``MMC1 マーク直後の write は無視され状態が一切変わらない`` () =
    let s = midShiftState ()
    let ignored = Mapper1.write { s with IgnoreNextWrite = true } 0x8000us 0x01uy

    ignored.ShiftReg |> should equal s.ShiftReg
    ignored.ShiftCount |> should equal s.ShiftCount
    ignored.Control |> should equal s.Control

[<Fact>]
let ``MMC1 の無視フラグは 1 回で消費され次の write は通常どおりシフトされる`` () =
    let s = midShiftState ()
    let ignored = Mapper1.write { s with IgnoreNextWrite = true } 0x8000us 0x01uy
    let next = Mapper1.write ignored 0x8000us 1uy

    next.ShiftCount |> should equal (s.ShiftCount + 1)
    next.ShiftReg |> should equal ((s.ShiftReg >>> 1) ||| 0x10uy)

[<Fact>]
let ``MMC1 は bit7 セット値でも無視する（連続サイクル 2 回目ではリセットが起きない）`` () =
    let s = midShiftState ()
    let ignored = Mapper1.write { s with IgnoreNextWrite = true } 0x8000us 0x80uy

    ignored.ShiftReg |> should equal s.ShiftReg
    ignored.ShiftCount |> should equal s.ShiftCount
    ignored.Control |> should equal 0x00uy // リセットが起きていれば 0x0C になる

[<Fact>]
let ``markRmwDummyWrite は MMC1 のみ ValueSome を返し他の MapperState では ValueNone`` () =
    match Mapper.markRmwDummyWrite (Mmc1 Mapper1.initial) with
    | ValueSome(Mmc1 s) -> s.IgnoreNextWrite |> should equal true
    | other -> failwithf "expected ValueSome(Mmc1 …), got %A" other

    // should equal ValueNone は期待値側の型引数が別に推論されて落ちるので、パターンマッチで見る
    match Mapper.markRmwDummyWrite Nrom with
    | ValueNone -> ()
    | ValueSome m -> failwithf "expected ValueNone (state を作らない), got %A" m

    match Mapper.markRmwDummyWrite (Uxrom Mapper2.initial) with
    | ValueNone -> ()
    | ValueSome m -> failwithf "expected ValueNone (state を作らない), got %A" m

[<Fact>]
let ``MMC1 256KB(16bank)では ChrBank0 bit4 が PRG のバンクに影響しない`` () =
    let cart = mkCart 16 // 256KB = numBanks=16 → outer 適用外（numBanks>16 が閾値）
    let s1 = writeReg Mapper1.initial 0xA000us 0x10
    let state = writeReg s1 0xE000us 5
    Mapper1.cpuRead state cart 0x8000us |> should equal 5uy // mode3 切替 = PrgBank&0x0F（outer 無視）
    Mapper1.cpuRead state cart 0xC000us |> should equal 15uy // 固定 = numBanks-1 = 15

[<Fact>]
let ``SNROM は CHR RAM 8KB・PRG RAM 8KB・PRG 256KB 以下の板`` () =
    Mapper1.isSnrom (mkCart 16) 0x2000 |> should equal true
    Mapper1.isSnrom (mkCart 32) 0x2000 |> should equal false
    Mapper1.isSnrom (mkCart 16) 0x4000 |> should equal false
    Mapper1.isSnrom (mkCart 16) 0x8000 |> should equal false

    Mapper1.isSnrom
        { mkCart 16 with
            ChrRom = Array.zeroCreate 0x2000 }
        0
    |> should equal false

    Mapper1.isSnrom
        { mkCart 16 with
            PrgRam = Array.zeroCreate 0x8000 }
        0x2000
    |> should equal false

[<Fact>]
let ``SNROM の PRG RAM は、4KB の CHR モードで A12 が選ぶバンクの bit4 で閉じる`` () =
    let s =
        writeReg (writeReg (writeReg Mapper1.initial 0x8000us 0x1E) 0xA000us 0x00) 0xC000us 0x10

    Mapper1.snromRamEnabled s false |> should equal true
    Mapper1.snromRamEnabled s true |> should equal false

[<Fact>]
let ``SNROM の PRG RAM は、8KB の CHR モードでは A12 によらずバンク 0 の bit4 で決まる`` () =
    let s =
        writeReg (writeReg (writeReg Mapper1.initial 0x8000us 0x0E) 0xA000us 0x10) 0xC000us 0x00

    Mapper1.snromRamEnabled s false |> should equal false
    Mapper1.snromRamEnabled s true |> should equal false

[<Fact>]
let ``SNROM でも PRG のレジスタの bit4 が立てば PRG RAM は閉じる`` () =
    let s = writeReg (writeReg Mapper1.initial 0x8000us 0x1E) 0xE000us 0x10
    Mapper1.snromRamEnabled s false |> should equal false

[<Fact>]
let ``SNROM の A12 は、4KB の CHR モードで 2 つのバンクの bit4 が違うときだけ効く`` () =
    let mode4k = writeReg Mapper1.initial 0x8000us 0x1E
    let mode8k = writeReg Mapper1.initial 0x8000us 0x0E

    Mapper1.snromA12Matters (writeReg (writeReg mode4k 0xA000us 0x00) 0xC000us 0x10)
    |> should equal true

    Mapper1.snromA12Matters (writeReg (writeReg mode4k 0xA000us 0x10) 0xC000us 0x10)
    |> should equal false

    Mapper1.snromA12Matters (writeReg (writeReg mode4k 0xA000us 0x01) 0xC000us 0x02)
    |> should equal false

    Mapper1.snromA12Matters (writeReg (writeReg mode8k 0xA000us 0x00) 0xC000us 0x10)
    |> should equal false
