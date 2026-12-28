module FsNes.Core.Tests.Integration.Mapper.BandaiFcgBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkBandaiCart () =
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

let private mkBandaiBus () =
    let cart = mkBandaiCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Mapper.create(16) は Bandai case を返す`` () =
    match Mapper.create (mkBandaiCart ()) with
    | Some(Bandai _) -> ()
    | other -> failwithf "expected Bandai, got %A" other

[<Fact>]
let ``Bus(Bandai): $x008 PRG select が Bus.read($8000)へ反映・$C000 は固定最終`` () =
    let bus0 = mkBandaiBus ()
    let bus1 = Bus.write bus0 0x8008us 0x05uy // PRG bank5
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 5uy
    vC |> should equal 15uy

[<Fact>]
let ``Bus(Bandai): latch+$x00A enable→CPU tick で down-counter が 0 到達し IRQ 発火（実配線）`` () =
    let bus0 = mkBandaiBus ()
    let bus1 = Bus.write bus0 0x800Bus 0x03uy // latch lo=3
    let bus2 = Bus.write bus1 0x800Cus 0x00uy // latch hi=0 → reload=3
    let bus3 = Bus.write bus2 0x800Aus 0x01uy // enable + counter=3 + ack
    Bus.irqVisible bus3 |> should equal false
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true

[<Fact>]
let ``Bus(Bandai): enable しなければ IRQ は立たない（対照）`` () =
    let bus0 = mkBandaiBus ()
    let bus1 = Bus.write bus0 0x800Bus 0x03uy
    let bus2 = Bus.write bus1 0x800Cus 0x00uy
    let bus3 = Bus.endCpuStep bus2 200
    Bus.irqVisible bus3 |> should equal false

[<Fact>]
let ``Bus(Bandai): $x00A 再書込で IRQ ラインが下りる（ack）`` () =
    let bus0 = mkBandaiBus ()
    let bus1 = Bus.write bus0 0x800Bus 0x02uy // latch lo=2
    let bus2 = Bus.write bus1 0x800Aus 0x01uy // enable + counter=2
    let bus3 = Bus.endCpuStep bus2 32
    Bus.irqVisible bus3 |> should equal true
    let bus4 = Bus.write bus3 0x800Aus 0x01uy // 再書込 → ack + counter=reload
    Bus.irqVisible bus4 |> should equal false

[<Fact>]
let ``Bus(Bandai): $6000-$7FFF read は EEPROM 出力(bit4)＝PrgRam 経路でない`` () =
    let bus0 = mkBandaiBus ()
    Bus.poke bus0 0x6000us 0x5Auy |> ignore // PrgRam は無効なので書けない
    let _, v = Bus.read bus0 0x6000us
    v |> should equal 0x10uy // 何も送っていない EEPROM は SDA が high（bit4 = 1）
