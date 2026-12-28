module FsNes.Core.Tests.Unit.Mapper.Mapper18Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// レジスタは低 4bit → 上位 4bit の 2 回に分けて書き、番地は addr &&& 0xF003 で見る。
// 出典: https://www.nesdev.org/wiki/INES_Mapper_018

/// PRG 256KB・CHR 128KB。各 8KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x2000)

    for b in 0..31 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (128 * 0x400)

    for b in 0..127 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 18
          PrgBanks = 16 // 16×16KB=256KB
          ChrBanks = 16 // 16×8KB=128KB
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 8192 }

/// PRG バンクを nibble×2（低→上位）で書く。lowAddr/highAddr は連番。
let private writePrg st lowAddr (bank: int) =
    let st1 = Mapper18.write st (uint16 lowAddr) (byte (bank &&& 0xF))
    Mapper18.write st1 (uint16 (lowAddr + 1)) (byte ((bank >>> 4) &&& 0xF))

[<Fact>]
let ``PRG: $8000/$A000/$C000 が 8KB 可変・$E000 は固定最終`` () =
    let cart = mkCart ()
    let mutable s = Mapper18.initial
    s <- writePrg s 0x8000 5 // $8000-$9FFF = bank5
    s <- writePrg s 0x8002 6 // $A000-$BFFF = bank6
    s <- writePrg s 0x9000 7 // $C000-$DFFF = bank7
    Mapper18.cpuRead s cart 0x8000us |> should equal 5uy
    Mapper18.cpuRead s cart 0xA000us |> should equal 6uy
    Mapper18.cpuRead s cart 0xC000us |> should equal 7uy
    Mapper18.cpuRead s cart 0xE000us |> should equal 31uy // 固定 最終 bank31

[<Fact>]
let ``PRG: nibble×2 で低4bit→上位4bit を合成（bank=0x1A）`` () =
    let cart = mkCart ()
    let mutable s = Mapper18.initial
    s <- Mapper18.write s 0x8000us 0x0Auy // 低 nibble
    s <- Mapper18.write s 0x8001us 0x01uy // 上位 nibble → bank=0x1A=26
    Mapper18.cpuRead s cart 0x8000us |> should equal 26uy

[<Fact>]
let ``CHR: 8 スロットを nibble×2 で個別選択`` () =
    let cart = mkCart ()
    let mutable s = Mapper18.initial
    // CHR reg 低/上位: $A000/$A001, $A002/$A003, $B000/$B001, ... $D002/$D003。
    let chrLow = [| 0xA000; 0xA002; 0xB000; 0xB002; 0xC000; 0xC002; 0xD000; 0xD002 |]

    for slot in 0..7 do
        let bank = slot * 5 // 0,5,10,...35
        s <- Mapper18.write s (uint16 chrLow.[slot]) (byte (bank &&& 0xF))
        s <- Mapper18.write s (uint16 (chrLow.[slot] + 1)) (byte ((bank >>> 4) &&& 0xF))

    let offs = Mapper18.chrBankOffsets s cart

    for slot in 0..7 do
        offs.[slot] |> should equal ((slot * 5) * 0x400)

[<Fact>]
let ``mirror: $F002 下位2bit → 0=H/1=V/2=1ScA/3=1ScB（Bandai と逆）`` () =
    let w v =
        Mapper18.write Mapper18.initial 0xF002us (byte v) |> Mapper18.mirror

    w 0 |> should equal Horizontal
    w 1 |> should equal Vertical
    w 2 |> should equal SingleScreenLower
    w 3 |> should equal SingleScreenUpper

[<Fact>]
let ``レジスタ decode は addr &&& 0xF003（$8004 は $8000 と同一）`` () =
    let cart = mkCart ()
    let s = Mapper18.write Mapper18.initial 0x8004us 0x03uy
    Mapper18.cpuRead s cart 0x8000us |> should equal 3uy

[<Fact>]
let ``IRQ 帯（$E000-$F001）と音源($F003)書込は banking を変えない`` () =
    let cart = mkCart ()

    let s =
        Mapper18.initial
        |> fun st -> Mapper18.write st 0xE000us 0x0Fuy // IRQ reload nibble
        |> fun st -> Mapper18.write st 0xF000us 0x0Fuy // IRQ reload+ack
        |> fun st -> Mapper18.write st 0xF001us 0x0Fuy // IRQ ctrl
        |> fun st -> Mapper18.write st 0xF003us 0x0Fuy // 音源

    Mapper18.cpuRead s cart 0x8000us |> should equal 0uy // bank0 のまま
    (Mapper18.chrBankOffsets s cart).[0] |> should equal 0 // CHR 変化なし
