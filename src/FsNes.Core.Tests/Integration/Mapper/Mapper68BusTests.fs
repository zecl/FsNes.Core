module FsNes.Core.Tests.Integration.Mapper.Mapper68BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 68
          PrgBanks = (128 * 1024) / (16 * 1024)
          ChrBanks = (128 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x4000))
      ChrRom = Array.init (128 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(68) は Sunsoft4 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Sunsoft4 _) -> ()
    | other -> failwithf "expected Sunsoft4, got %A" other

[<Fact>]
let ``Bus(Sunsoft4): CHR-NT enable で $C000/$D000 の CHR-ROM が NT に解決（read-only）`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    // NT reg0=$05(→0x85=133)、reg1=$06(→0x86=134)。$E000=$10 は CHR-NT enable + Vertical
    let bus1 = Bus.write bus0 0xC000us 0x05uy
    let bus2 = Bus.write bus1 0xD000us 0x06uy
    let _ = Bus.write bus2 0xE000us 0x10uy
    // 133%128=5、134%128=6
    ppuBus.Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]
    ppuBus.Read(0x2400us) |> should equal cart.ChrRom.[6 * 0x400]
    ppuBus.Read(0x2800us) |> should equal cart.ChrRom.[5 * 0x400]
    ppuBus.Write(0x2000us, 0xFFuy)
    ppuBus.Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]

[<Fact>]
let ``Bus(Sunsoft4): CHR-NT disable(CIRAM mode)は書込可の内蔵 CIRAM`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    // $E000=$01 は CIRAM mode + Horizontal
    let _ = Bus.write bus0 0xE000us 0x01uy
    ppuBus.Write(0x2000us, 0x33uy) // slot0
    ppuBus.Write(0x2800us, 0x44uy) // slot2
    ppuBus.Read(0x2000us) |> should equal 0x33uy
    ppuBus.Read(0x2400us) |> should equal 0x33uy
    ppuBus.Read(0x2800us) |> should equal 0x44uy
