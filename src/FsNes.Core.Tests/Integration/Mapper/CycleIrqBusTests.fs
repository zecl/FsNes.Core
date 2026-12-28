module FsNes.Core.Tests.Integration.Mapper.CycleIrqBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkBus (mapperId: int) =
    let cart =
        { Header =
            { Mapper = mapperId
              PrgBanks = 8
              ChrBanks = 16
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (128 * 1024)
          ChrRom = Array.zeroCreate<byte> (128 * 1024)
          PrgRam = Array.zeroCreate<byte> 8192 }

    let mapper = Mapper.create cart |> Option.get
    Bus.create cart mapper (PpuState.create ()) (PpuBus(cart.ChrRom, cart.Header.Mirror))

let private writes (bus: BusState) (regs: (uint16 * byte) list) =
    regs |> List.fold (fun b (a, v) -> Bus.write b a v) bus

let private firesWithinCycles (mapperId: int) (regs: (uint16 * byte) list) =
    let bus = writes (mkBus mapperId) regs
    Bus.irqVisible bus |> should equal false
    Bus.irqVisible (Bus.endCpuStep bus 64) |> should equal true

[<Fact>]
let ``Bus(VRC4 21): latch と control の書き込みのあと、CPU サイクルで IRQ が立つ`` () =
    firesWithinCycles 21 [ 0xF000us, 0x00uy; 0xF002us, 0x0Fuy; 0xF004us, 0x06uy ]

[<Fact>]
let ``Bus(FME7 69): counter と control の書き込みのあと、CPU サイクルで IRQ が立つ`` () =
    firesWithinCycles
        69
        [ 0x8000us, 0x0Euy
          0xA000us, 0x05uy
          0x8000us, 0x0Fuy
          0xA000us, 0x00uy
          0x8000us, 0x0Duy
          0xA000us, 0x81uy ]

[<Fact>]
let ``Bus(Irem 65): reload と enable の書き込みのあと、CPU サイクルで IRQ が立つ`` () =
    firesWithinCycles 65 [ 0x9005us, 0x00uy; 0x9006us, 0x03uy; 0x9004us, 0x00uy; 0x9003us, 0x80uy ]
