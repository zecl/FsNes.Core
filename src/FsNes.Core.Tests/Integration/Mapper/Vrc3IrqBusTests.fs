module FsNes.Core.Tests.Integration.Mapper.Vrc3IrqBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkVrc3Cart () =
    { Header =
        { Mapper = 73
          PrgBanks = 8
          ChrBanks = 0
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate<byte> (8 * 0x4000)
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkVrc3Bus () =
    let cart = mkVrc3Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Bus(VRC3): latch+control enable→CPU tick で IRQ 発火→irqVisible`` () =
    let bus0 = mkVrc3Bus ()
    // latch=0xFFF0 → overflow まで 16 tick
    let bus1 = Bus.write bus0 0x8000us 0x00uy // bits0-3=0
    let bus2 = Bus.write bus1 0x9000us 0x0Fuy // bits4-7=F
    let bus3 = Bus.write bus2 0xA000us 0x0Fuy // bits8-11=F
    let bus4 = Bus.write bus3 0xB000us 0x0Fuy // bits12-15=F
    let bus5 = Bus.write bus4 0xC000us 0x02uy // E=1 / M=0(16bit)
    Bus.irqVisible bus5 |> should equal false
    let bus6 = Bus.endCpuStep bus5 64
    Bus.irqVisible bus6 |> should equal true

[<Fact>]
let ``Bus(VRC3): enable しなければ IRQ は立たない（対照）`` () =
    let bus0 = mkVrc3Bus ()
    let bus1 = Bus.write bus0 0x8000us 0x00uy
    let bus2 = Bus.write bus1 0x9000us 0x0Fuy
    let bus3 = Bus.write bus2 0xA000us 0x0Fuy
    let bus4 = Bus.write bus3 0xB000us 0x0Fuy
    let bus5 = Bus.endCpuStep bus4 200
    Bus.irqVisible bus5 |> should equal false

[<Fact>]
let ``Bus(VRC3): ack($D000)で IRQ ラインが下りる`` () =
    let bus0 = mkVrc3Bus ()
    let bus1 = Bus.write bus0 0x9000us 0x0Fuy
    let bus2 = Bus.write bus1 0xA000us 0x0Fuy
    let bus3 = Bus.write bus2 0xB000us 0x0Fuy // latch=0xFFF0
    let bus4 = Bus.write bus3 0xC000us 0x02uy // E=1
    let bus5 = Bus.endCpuStep bus4 64
    Bus.irqVisible bus5 |> should equal true
    let bus6 = Bus.write bus5 0xD000us 0x00uy
    Bus.irqVisible bus6 |> should equal false

[<Fact>]
let ``Bus(VRC3): $6000-$7FFF work RAM が write→read で往復する`` () =
    let bus0 = mkVrc3Bus ()
    let bus1 = Bus.write bus0 0x6000us 0x5Auy
    let bus2 = Bus.write bus1 0x7FFFus 0xA5uy
    let bus3, v0 = Bus.read bus2 0x6000us
    let _, v1 = Bus.read bus3 0x7FFFus
    v0 |> should equal 0x5Auy
    v1 |> should equal 0xA5uy
