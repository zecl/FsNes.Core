module FsNes.Core.Tests.Unit.Emulator.Mmc2SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

let private chrLen = 128 * 1024

let private mkMmc2Cart () =
    let chr = Array.zeroCreate<byte> chrLen

    for bank in 0..31 do
        chr.[bank * 0x1000] <- byte bank

    { Header =
        { Mapper = 9
          PrgBanks = 4
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate<byte> (8 * 0x2000)
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``MMC2 CHR ラッチ島が save-state で round-trip する`` () =
    let cart = mkMmc2Cart ()
    let m = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    // レジスタとラッチの選択を、初めの値から動かす
    let unit = NesMachine.chrLatch m |> Option.get
    unit.ApplyChrWrite(0xB000us, 3uy) // Bank0FD=3
    unit.ApplyChrWrite(0xC000us, 7uy) // Bank0FE=7
    unit.ApplyChrWrite(0xD000us, 2uy) // Bank1FD=2
    unit.ApplyChrWrite(0xE000us, 9uy) // Bank1FE=9
    unit.ApplyFetch 0x0FE8us |> ignore // Latch0=FE
    let expected = unit.ChrBankOffsets chrLen

    let dto = SaveState.toDto m
    let fresh = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)

    match SaveState.applyDto fresh dto with
    | Error e -> failwithf "applyDto failed: %s" e
    | Ok loaded ->
        let loadedLatch = NesMachine.chrLatch loaded |> Option.get
        // 窓 0 は FE で bank 7
        loadedLatch.ChrBankOffsets chrLen |> should equal expected
        (loadedLatch.ChrBankOffsets chrLen).[0] |> should equal (7 * 0x1000)

[<Fact>]
let ``MMC2 load 直後の PpuBus chrBanks が島と整合`` () =
    let cart = mkMmc2Cart ()
    let m = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    let unit = NesMachine.chrLatch m |> Option.get
    unit.ApplyChrWrite(0xB000us, 5uy)
    unit.ApplyFetch 0x1FE8us |> ignore // Latch1=FE
    let dto = SaveState.toDto m

    let fresh = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)

    match SaveState.applyDto fresh dto with
    | Error e -> failwithf "applyDto failed: %s" e
    | Ok loaded ->
        // 描画が読む PpuBus のバンクを、$0000 の読みで見る
        (NesMachine.ppuBus loaded).Read 0x0000us |> should equal 5uy // 窓0=FD=bank5
