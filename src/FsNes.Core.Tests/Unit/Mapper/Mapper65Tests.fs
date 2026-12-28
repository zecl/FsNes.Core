module FsNes.Core.Tests.Unit.Mapper.Mapper65Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Irem H3001（mapper 65）の banking。出典: NESdev INES_Mapper_065

/// PRG 256KB・CHR 256KB。各 8KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x2000)

    for b in 0..31 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (256 * 0x400)

    for b in 0..255 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 65
          PrgBanks = 16 // 16×16KB=256KB
          ChrBanks = 32 // 32×8KB=256KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

[<Fact>]
let ``PRG: $8000/$A000/$C000 が 8KB 可変・$E000 は固定最終`` () =
    let cart = mkCart ()

    let s =
        Mapper65.initial
        |> fun st -> Mapper65.write st 0x8000us 5uy // $8000-$9FFF = bank5
        |> fun st -> Mapper65.write st 0xA000us 6uy // $A000-$BFFF = bank6
        |> fun st -> Mapper65.write st 0xC000us 7uy // $C000-$DFFF = bank7

    Mapper65.cpuRead s cart 0x8000us |> should equal 5uy
    Mapper65.cpuRead s cart 0xA000us |> should equal 6uy
    Mapper65.cpuRead s cart 0xC000us |> should equal 7uy
    Mapper65.cpuRead s cart 0xE000us |> should equal 31uy // 固定 最終 bank31

[<Fact>]
let ``power-on PRG デフォルト: window0=0/1=1/2=次末尾/3=末尾`` () =
    // 起動時のコードが、バンクを書く前に $C000 の次末尾バンクを JSR する。初期値を全部 0 にすると動かない
    let cart = mkCart () // 32×8KB=256KB
    let offs = Mapper65.prgBankOffsets Mapper65.initial cart
    offs.[0] |> should equal (0 * 0x2000)
    offs.[1] |> should equal (1 * 0x2000)
    offs.[2] |> should equal (30 * 0x2000) // 0xFE % 32 = 30（次末尾）
    offs.[3] |> should equal (31 * 0x2000) // 固定末尾

[<Fact>]
let ``prgBankOffsets: 4 窓(可変3 + 固定最終)を byte offset で返す`` () =
    let cart = mkCart ()
    let s = Mapper65.write Mapper65.initial 0x8000us 3uy
    let offs = Mapper65.prgBankOffsets s cart
    offs.[0] |> should equal (3 * 0x2000)
    offs.[3] |> should equal (31 * 0x2000) // 固定最終

[<Fact>]
let ``CHR: $B000-$B007 が 8 スロットを個別選択(1KB バンク番号・低3bit=index)`` () =
    let cart = mkCart ()
    let mutable s = Mapper65.initial

    for slot in 0..7 do
        s <- Mapper65.write s (uint16 (0xB000 + slot)) (byte (slot * 10))

    let offs = Mapper65.chrBankOffsets s cart

    for slot in 0..7 do
        offs.[slot] |> should equal (slot * 10 * 0x400)

[<Fact>]
let ``mirror: $9001 bit7=1 で Horizontal・bit7=0 で Vertical`` () =
    let sH = Mapper65.write Mapper65.initial 0x9001us 0x80uy
    Mapper65.mirrorMode sH |> should equal Horizontal
    let sV = Mapper65.write Mapper65.initial 0x9001us 0x00uy
    Mapper65.mirrorMode sV |> should equal Vertical

[<Fact>]
let ``IRQ 番地($9003-$9006)は banking write が無視する(State 不変)`` () =
    let s0 = Mapper65.initial

    let s1 =
        s0
        |> fun s -> Mapper65.write s 0x9003us 0x80uy
        |> fun s -> Mapper65.write s 0x9004us 0xFFuy
        |> fun s -> Mapper65.write s 0x9005us 0x12uy
        |> fun s -> Mapper65.write s 0x9006us 0x34uy

    s1 |> should equal s0 // IRQ は MapperState の側で受ける

[<Fact>]
let ``MapperState: mapper65 で Irem case を生成する`` () =
    let cart = mkCart ()
    Mapper.create cart |> should not' (equal None)

[<Fact>]
let ``MapperState: applyIremIrqWrite が $9003-$9006 を IRQ カウンタへ振り分け発火する`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    // reload=2（$9005 hi=0 / $9006 lo=2）→ $9004 で counter ロード → $9003 bit7 で enable
    Mapper.applyIremIrqWrite st 0x9005us 0x00uy
    Mapper.applyIremIrqWrite st 0x9006us 0x02uy
    Mapper.applyIremIrqWrite st 0x9004us 0x00uy // reload
    Mapper.applyIremIrqWrite st 0x9003us 0x80uy // enable + ack
    Mapper.cycleIrqPending st |> should equal false
    Mapper.tickCycleIrq st // 2 → 1
    Mapper.tickCycleIrq st // 1 → 0 発火
    Mapper.cycleIrqPending st |> should equal true

[<Fact>]
let ``MapperState: mirrorMode が $9001 の動的ミラーを反映する`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x9001us 0x80uy // H
    Mapper.currentMirror st2 cart |> should equal Horizontal
