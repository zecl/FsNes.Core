module FsNes.Core.Tests.Unit.Mapper.PrgBankOffsetsTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// prgBankOffsets から出した位置の値が、cpuRead で読んだ値と一致するかを見る

/// PrgRom[i] = byte(i&0xFF)。prgBanks は 16KB 単位
let private mkCart (mapper: int) (prgBanks: int) : Cartridge =
    let prg = Array.init (prgBanks * 0x4000) (fun i -> byte (i ^^^ (i >>> 13)))

    { Header =
        { Mapper = mapper
          PrgBanks = prgBanks
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

/// 各 8KB 窓の代表の番地で cpuRead と prgBankOffsets を突き合わせる
let private driftCheck (state: MapperState) (cart: Cartridge) =
    let offsets = Mapper.prgBankOffsets state cart
    offsets.Length |> should equal 4

    for region in 0..3 do
        (offsets.[region] / 0x2000) |> should lessThan (cart.PrgRom.Length / 0x2000)

        for idx in [ 0; 0x100; 0x1FFF ] do
            let addr = uint16 (0x8000 + region * 0x2000 + idx)
            let actual = Mapper.cpuRead state cart addr
            let derived = cart.PrgRom.[(offsets.[region] + idx) % cart.PrgRom.Length]
            actual |> should equal derived

// 5bit 値を LSB から 5 回書いて MMC1 レジスタを確定。
let private writeReg (s: Mapper1.State) (addr: uint16) (value: int) =
    [ 0..4 ]
    |> List.fold (fun st i -> Mapper1.write st addr (byte ((value >>> i) &&& 1))) s

[<Fact>]
let ``NROM 32KB は線形 [0,2000,4000,6000] で、cpuRead と一致`` () =
    let cart = mkCart 0 2 // 32KB

    Mapper.prgBankOffsets Nrom cart |> should equal [| 0; 0x2000; 0x4000; 0x6000 |]

    driftCheck Nrom cart

[<Fact>]
let ``NROM 16KB は $C000 が $8000 のミラー [0,2000,0,2000] で、cpuRead と一致`` () =
    let cart = mkCart 0 1 // 16KB
    Mapper.prgBankOffsets Nrom cart |> should equal [| 0; 0x2000; 0; 0x2000 |]
    driftCheck Nrom cart

[<Fact>]
let ``CNROM は PRG 固定(NROM 同型)で、cpuRead と一致`` () =
    driftCheck (Cnrom Mapper3.initial) (mkCart 3 2) // 32KB 線形
    driftCheck (Cnrom Mapper3.initial) (mkCart 3 1) // 16KB ミラー

[<Fact>]
let ``GxROM の全 PRG 32KB バンクと過大選択で cpuRead と一致`` () =
    let cart = mkCart 66 8 // 128KB = 4×32KB バンク

    for bank in [ 0; 1; 2; 3; 7 ] do // 7 = 過大選択（7%4=3）
        driftCheck (Gxrom { PrgBank = bank; ChrBank = 0 }) cart

[<Fact>]
let ``Color Dreams の全 PRG 32KB バンクと過大選択で cpuRead と一致`` () =
    let cart = mkCart 11 8 // 128KB = 4×32KB

    for bank in [ 0; 1; 2; 3; 7 ] do // 7 = 過大（7%4=3）
        driftCheck (Colordreams { PrgBank = bank; ChrBank = 0 }) cart

[<Fact>]
let ``Camerica の可変バンク、$C000 固定、過大選択で cpuRead と一致`` () =
    let cart = mkCart 71 8 // 128KB = 8×16KB

    for bank in [ 0; 1; 5; 7; 15 ] do // 15 = 過大（15%8=7）
        driftCheck (Camerica { PrgBank = bank }) cart

[<Fact>]
let ``MMC1 の全 PRG モード(0-3)で cpuRead と一致`` () =
    let cart = mkCart 1 8 // 128KB

    for mode in 0..3 do
        let ctrl = writeReg Mapper1.initial 0x8000us ((mode <<< 2) ||| 0x3)
        let st = writeReg ctrl 0xE000us 5
        driftCheck (Mmc1 st) cart

[<Fact>]
let ``MMC1A の全 PRG モード(0-3)と全 PRG バンクで cpuRead と一致`` () =
    let cart = mkCart 155 16

    for mode in 0..3 do
        let ctrl = writeReg Mapper1.initial 0x8000us (mode <<< 2)

        for prg in 0..31 do
            driftCheck (Mmc1a(writeReg ctrl 0xE000us prg)) cart

[<Fact>]
let ``MMC3 の全 PRG モード(0,1)で cpuRead と一致`` () =
    let cart = mkCart 4 8 // 64KB = 8×8KB

    for prgMode in 0..1 do
        let banks = Array.copy Mapper4.initial.Banks
        banks.[6] <- 3uy
        banks.[7] <- 5uy

        let st =
            { Mapper4.initial with
                BankSelect = byte (prgMode <<< 6)
                Banks = banks }

        driftCheck (Mmc3 st) cart

[<Fact>]
let ``MMC3 のバンクレジスタの過大選択でも正規化されて cpuRead と一致`` () =
    let cart = mkCart 4 8 // 8×8KB（有効 bank 0-7）

    let banks = Array.copy Mapper4.initial.Banks
    banks.[6] <- 17uy // 過大選択（8 バンクしかない）
    banks.[7] <- 99uy

    let st = { Mapper4.initial with Banks = banks }
    driftCheck (Mmc3 st) cart

[<Fact>]
let ``UxROM の可変バンク、$C000 最終固定、過大選択で cpuRead と一致`` () =
    let cart = mkCart 2 8 // 128KB = 8×16KB

    for bank in [ 0; 1; 5; 7; 15 ] do // 15 = 過大（15%8=7＝最終バンク）
        driftCheck (Uxrom { PrgBank = bank }) cart

[<Fact>]
let ``AxROM の 32KB 一括バンクと過大選択で cpuRead と一致`` () =
    let cart = mkCart 7 8 // 128KB = 4×32KB

    for bank in [ 0; 1; 2; 3; 7 ] do // 7 = 過大（7&0x0F=7, 7%4=3）
        driftCheck (Axrom { Bank = bank }) cart

[<Fact>]
let ``AxROM bit4(ミラーページ)は PRG offset に影響しない`` () =
    let cart = mkCart 7 8

    Mapper.prgBankOffsets (Axrom { Bank = 1 }) cart
    |> should equal (Mapper.prgBankOffsets (Axrom { Bank = 0x11 }) cart)

    driftCheck (Axrom { Bank = 0x11 }) cart
