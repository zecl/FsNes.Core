module FsNes.Core.Tests.Unit.Mapper.BandaiFcgTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// LZ93D50（mapper 16 submapper 5）の banking。出典: NESdev INES_Mapper_016

/// PRG 256KB・CHR 256KB。各 16KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x4000)

    for b in 0..15 do
        prg.[b * 0x4000] <- byte b

    let chr = Array.zeroCreate<byte> (256 * 0x400)

    for b in 0..255 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 16
          PrgBanks = 16
          ChrBanks = 32 // 32×8KB=256KB
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``PRG: $x008 で 16KB 可変 $8000 / $C000 は固定最終`` () =
    let cart = mkCart ()
    let s = BandaiFcg.write BandaiFcg.initial 0x8008us 0x05uy // bank5
    BandaiFcg.cpuRead s cart 0x8000us |> should equal 5uy // 可変 bank5
    BandaiFcg.cpuRead s cart 0xC000us |> should equal 15uy // 固定 最終 bank15

[<Fact>]
let ``PRG: バンク番号は bits0-3（16バンク）`` () =
    let cart = mkCart ()
    let s = BandaiFcg.write BandaiFcg.initial 0x8008us 0xF9uy
    BandaiFcg.cpuRead s cart 0x8000us |> should equal 9uy

[<Fact>]
let ``CHR: $x000-$x007 が 1KB×8 バンクを個別選択（full byte）`` () =
    let cart = mkCart ()
    let mutable s = BandaiFcg.initial

    for slot in 0..7 do
        s <- BandaiFcg.write s (uint16 (0x8000 + slot)) (byte (slot * 10)) // slot 0→0, 1→10, ... 7→70

    let offs = BandaiFcg.chrBankOffsets s cart

    for slot in 0..7 do
        offs.[slot] |> should equal ((slot * 10) * 0x400)

[<Fact>]
let ``CHR: バンク番号は full byte（256 バンク＝256KB を全域アクセス可）`` () =
    let cart = mkCart ()
    let s = BandaiFcg.write BandaiFcg.initial 0x8000us 0xFFuy // slot0 = bank255
    let offs = BandaiFcg.chrBankOffsets s cart
    offs.[0] |> should equal (255 * 0x400)

[<Fact>]
let ``mirror: $x009 下位2bit → 0=V/1=H/2=1ScA/3=1ScB`` () =
    let w v =
        (BandaiFcg.write BandaiFcg.initial 0x8009us (byte v)) |> BandaiFcg.mirror

    w 0 |> should equal Vertical
    w 1 |> should equal Horizontal
    w 2 |> should equal SingleScreenLower
    w 3 |> should equal SingleScreenUpper

[<Fact>]
let ``レジスタは $8000-$FFFF 全域で low nibble decode（$9008 も PRG select）`` () =
    let cart = mkCart ()
    let s = BandaiFcg.write BandaiFcg.initial 0x9008us 0x03uy
    BandaiFcg.cpuRead s cart 0x8000us |> should equal 3uy

[<Fact>]
let ``IRQ/EEPROM 帯（$x00A-$x00D）書込は banking を変えない`` () =
    let cart = mkCart ()

    let s =
        BandaiFcg.initial
        |> fun st -> BandaiFcg.write st 0x800Aus 0x05uy // IRQ control
        |> fun st -> BandaiFcg.write st 0x800Bus 0x05uy // IRQ latch lo
        |> fun st -> BandaiFcg.write st 0x800Cus 0x05uy // IRQ latch hi
        |> fun st -> BandaiFcg.write st 0x800Dus 0x05uy // EEPROM

    BandaiFcg.cpuRead s cart 0x8000us |> should equal 0uy // bank0 のまま
    (BandaiFcg.chrBankOffsets s cart).[0] |> should equal 0 // CHR 変化なし
