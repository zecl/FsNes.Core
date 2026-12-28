module FsNes.Core.Tests.Integration.Mapper.Mmc2LatchBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

/// 各 4KB CHR バンクの先頭にバンク番号が入っている
let private mkMmc2Cart () =
    let chr = Array.zeroCreate<byte> (128 * 1024)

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

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Bus.create(MMC2): CPU write→CHRレジスタ反映→PPUフェッチでラッチ flip（実配線）`` () =
    let cart = mkMmc2Cart ()
    let bus0 = mkBus cart
    // $B000 は FD 側、$C000 は FE 側のバンク。電源投入時のラッチは FD
    let bus1 = Bus.write bus0 0xB000us 1uy
    let bus2 = Bus.write bus1 0xC000us 6uy

    bus2.PpuBus.Read 0x0000us |> should equal 1uy
    // $0FE8 を読むとラッチが FE へ変わる
    bus2.PpuBus.Read 0x0FE8us |> ignore
    bus2.PpuBus.Read 0x0000us |> should equal 6uy

[<Fact>]
let ``Bus.create(MMC2): SuppressDuringRender=false（render 中もラッチ駆動）`` () =
    let bus = mkBus (mkMmc2Cart ())
    bus.PpuBus.SuppressDuringRender |> should equal false

[<Fact>]
let ``Bus.create(非MMC2): SuppressDuringRender=true`` () =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (2 * 0x4000)
          ChrRom = Array.zeroCreate<byte> 8192
          PrgRam = Array.zeroCreate<byte> 8192 }

    (mkBus cart).PpuBus.SuppressDuringRender |> should equal true
