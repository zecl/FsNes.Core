module FsNes.Core.Tests.Integration.Mapper.Vrc6AudioBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Apu

/// endCpuStep は CPU の命令を実行しないので、PRG の中身は何でもよい
let private mkVrc6Cart () =
    { Header =
        { Mapper = 24
          PrgBanks = 8 // 128KB（16KB×8）
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate<byte> (16 * 0x2000) // 128KB
      ChrRom = Array.zeroCreate<byte> (128 * 1024)
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkVrc6Bus () =
    let cart = mkVrc6Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Bus(VRC6): 音源 enable→PCM が非 silence`` () =
    let bus0 = mkVrc6Bus ()
    // $9000 = 1001_1111 は DC(M=1) で volume 15。duty を無視して常に 15 が出る
    let bus1 = Bus.write bus0 0x9000us 0x9Fuy
    let bus2 = Bus.write bus1 0x9002us 0x80uy
    let bus3 = Bus.endCpuStep bus2 4000
    let _, samples = Apu.drainPcm bus3.Apu
    samples |> Array.exists (fun x -> x > 0s) |> should equal true

[<Fact>]
let ``Bus(VRC6): 音源を enable しなければ silence`` () =
    let bus0 = mkVrc6Bus ()
    let bus1 = Bus.endCpuStep bus0 4000
    let _, samples = Apu.drainPcm bus1.Apu
    samples |> Array.forall (fun x -> x = 0s) |> should equal true

[<Fact>]
let ``Bus(VRC6): halt($9003 bit0)は位相を止めるだけで、DC の音量は出続ける`` () =
    let bus0 = mkVrc6Bus ()
    let bus1 = Bus.write bus0 0x9000us 0x9Fuy // DC volume=15
    let bus2 = Bus.write bus1 0x9002us 0x80uy // enable
    let bus3 = Bus.write bus2 0x9003us 0x01uy // halt=1
    let bus4 = Bus.endCpuStep bus3 4000
    let _, samples = Apu.drainPcm bus4.Apu
    samples |> Array.exists (fun x -> x > 0s) |> should equal true
