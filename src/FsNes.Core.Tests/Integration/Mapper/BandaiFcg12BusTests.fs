module FsNes.Core.Tests.Integration.Mapper.BandaiFcg12BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x4000) // 256KB

    for b in 0..15 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 16
          PrgBanks = 16
          ChrBanks = 32
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (256 * 0x400)
      PrgRam = Array.zeroCreate<byte> 8192 }

// 合成の ROM は Mapper.create だと submapper 5 になるので、FCG-2 を直に組む。
let private mkFcg12Bus () =
    let cart = mkCart ()

    let mapper =
        Bandai(BandaiFcg.initialFcg12, BandaiFcgIrq(true), SerialEeprom(C24C02))

    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

let private mkSub5Bus () =
    let cart = mkCart ()
    let mapper = Mapper.create cart |> Option.get // submapper 5 になる
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``FCG-2: $6008 write が PRG banking を切替（$8000 read に反映・end-to-end）`` () =
    let bus0 = mkFcg12Bus ()
    let bus1 = Bus.write bus0 0x6008us 0x05uy
    Bus.read bus1 0x8000us |> snd |> should equal 5uy

[<Fact>]
let ``FCG-2: $6009 write が mirror を切替（PpuBus 反映）`` () =
    let cart = mkCart ()

    let mapper =
        Bandai(BandaiFcg.initialFcg12, BandaiFcgIrq(true), SerialEeprom(C24C02))

    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let _ = Bus.write bus0 0x6009us 0x01uy
    // Horizontal では $2000 と $2800 が別のバンク
    ppuBus.Write(0x2000us, 0x11uy)
    ppuBus.Write(0x2800us, 0x22uy)
    ppuBus.Read(0x2000us) |> should equal 0x11uy
    ppuBus.Read(0x2800us) |> should equal 0x22uy

[<Fact>]
let ``FCG-2: $600A-$600C で IRQ を counter 直書き→enable→tick で発火（end-to-end）`` () =
    let bus0 = mkFcg12Bus ()
    let bus1 = Bus.write bus0 0x600Bus 0x02uy // counter lo
    let bus2 = Bus.write bus1 0x600Cus 0x00uy // counter hi
    let bus3 = Bus.write bus2 0x600Aus 0x01uy // enable
    Bus.irqVisible bus3 |> should equal false
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true

[<Fact>]
let ``FCG-2: $8000-$FFFF write は banking を変えない（帯外・sub5 と別帯）`` () =
    let bus0 = mkFcg12Bus ()
    let bus1 = Bus.write bus0 0x8008us 0x07uy
    Bus.read bus1 0x8000us |> snd |> should equal 0uy

[<Fact>]
let ``sub5: $6000-$7FFF write は banking に波及しない（FCG-2 seam 非適用）`` () =
    let bus0 = mkSub5Bus ()
    let bus1 = Bus.write bus0 0x6008us 0x05uy
    Bus.read bus1 0x8000us |> snd |> should equal 0uy
    let bus2 = Bus.write bus1 0x8008us 0x05uy
    Bus.read bus2 0x8000us |> snd |> should equal 5uy
