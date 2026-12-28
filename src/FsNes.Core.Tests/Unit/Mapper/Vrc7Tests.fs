module FsNes.Core.Tests.Unit.Mapper.Vrc7Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Konami VRC7（mapper 85）の banking。基板の違いで 2 本目のレジスタは A4（$x010）か A3（$x008）が選ぶので、両方を受ける

/// 各 8KB PRG バンク先頭に bank 番号を書いた VRC7 カートリッジ。
let private mkCart (prgBank8: int) =
    let prg = Array.zeroCreate<byte> (prgBank8 * 0x2000)

    for b in 0 .. prgBank8 - 1 do
        prg.[b * 0x2000] <- byte b
        prg.[b * 0x2000 + 0x1FFF] <- byte (b + 100)

    { Header =
        { Mapper = 85
          PrgBanks = prgBank8 / 2
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (128 * 1024)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``variantFor7: A4/A3 wire-both で $x000=idx0・$x010/$x008=idx1`` () =
    let v = Vrc7.variantFor7 85
    Vrc.regIndex v 0x8000us |> should equal 0 // どちらの pin も立たず=idx0
    Vrc.regIndex v 0x8010us |> should equal 1 // A4=idx1（VRC7a）
    Vrc.regIndex v 0x8008us |> should equal 1 // A3=idx1（VRC7b）

[<Fact>]
let ``VRC7 PRG: $8000/$8010/$9000 可変 + $E000 固定(最終)`` () =
    let cart = mkCart 16 // 16 バンク（128KB）
    let v = Vrc7.variantFor7 85

    let s =
        Vrc7.initial
        |> fun st -> Vrc7.write v st 0x8000us 3uy // PRG@$8000 = bank3
        |> fun st -> Vrc7.write v st 0x8010us 5uy // PRG@$A000 = bank5（A4）
        |> fun st -> Vrc7.write v st 0x9000us 7uy // PRG@$C000 = bank7

    Vrc7.cpuRead s cart 0x8000us |> should equal 3uy // $8000 = bank3
    Vrc7.cpuRead s cart 0xA000us |> should equal 5uy // $A000 = bank5
    Vrc7.cpuRead s cart 0xC000us |> should equal 7uy // $C000 = bank7
    Vrc7.cpuRead s cart 0xE000us |> should equal 15uy // 固定 最終 bank15

[<Fact>]
let ``VRC7 PRG: $8008(A3・VRC7b)も $A000 を選ぶ（wire-both）`` () =
    let cart = mkCart 16
    let v = Vrc7.variantFor7 85
    let s = Vrc7.write v Vrc7.initial 0x8008us 6uy // A3 でも PRG@$A000
    Vrc7.cpuRead s cart 0xA000us |> should equal 6uy

[<Fact>]
let ``VRC7 CHR: $A000-$D000 の 8 レジスタを 1KB 単位で選択`` () =
    let v = Vrc7.variantFor7 85

    let s =
        Vrc7.initial
        |> fun st -> Vrc7.write v st 0xA000us 0x10uy // CHR reg0
        |> fun st -> Vrc7.write v st 0xA010us 0x11uy // CHR reg1（A4）
        |> fun st -> Vrc7.write v st 0xB000us 0x12uy // CHR reg2
        |> fun st -> Vrc7.write v st 0xB010us 0x13uy // CHR reg3
        |> fun st -> Vrc7.write v st 0xC000us 0x14uy // CHR reg4
        |> fun st -> Vrc7.write v st 0xC010us 0x15uy // CHR reg5
        |> fun st -> Vrc7.write v st 0xD000us 0x16uy // CHR reg6
        |> fun st -> Vrc7.write v st 0xD010us 0x17uy // CHR reg7

    let offs = Vrc7.chrBankOffsets s

    offs
    |> should
        equal
        [| 0x10 * 0x400
           0x11 * 0x400
           0x12 * 0x400
           0x13 * 0x400
           0x14 * 0x400
           0x15 * 0x400
           0x16 * 0x400
           0x17 * 0x400 |]

[<Fact>]
let ``VRC7 mirror: $E000 bits1-0 = V/H/一画面 L/U`` () =
    let v = Vrc7.variantFor7 85
    Vrc7.mirror (Vrc7.write v Vrc7.initial 0xE000us 0uy) |> should equal Vertical
    Vrc7.mirror (Vrc7.write v Vrc7.initial 0xE000us 1uy) |> should equal Horizontal

    Vrc7.mirror (Vrc7.write v Vrc7.initial 0xE000us 2uy)
    |> should equal SingleScreenLower

    Vrc7.mirror (Vrc7.write v Vrc7.initial 0xE000us 3uy)
    |> should equal SingleScreenUpper

[<Fact>]
let ``VRC7 WRAM enable: $E000 bit7`` () =
    let v = Vrc7.variantFor7 85
    Vrc7.prgRamEnabled Vrc7.initial |> should equal false // 初期は無効

    Vrc7.prgRamEnabled (Vrc7.write v Vrc7.initial 0xE000us 0x80uy)
    |> should equal true // S=1

    Vrc7.prgRamEnabled (Vrc7.write v Vrc7.initial 0xE000us 0x00uy)
    |> should equal false

[<Fact>]
let ``VRC7 $E000 の mirror と WRAM enable は独立に効く`` () =
    let v = Vrc7.variantFor7 85
    let s = Vrc7.write v Vrc7.initial 0xE000us 0x83uy // S=1 + mirror=3
    Vrc7.mirror s |> should equal SingleScreenUpper
    Vrc7.prgRamEnabled s |> should equal true
