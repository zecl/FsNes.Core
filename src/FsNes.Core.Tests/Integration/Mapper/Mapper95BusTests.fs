module FsNes.Core.Tests.Integration.Mapper.Mapper95BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Emulator

let private mkM95Cart () =
    { Header =
        { Mapper = 95
          PrgBanks = (128 * 1024) / (16 * 1024)
          ChrBanks = (32 * 1024) / (8 * 1024)
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (32 * 1024) (fun i -> byte (i / 0x400))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private selectData (bus: BusState) (reg: byte) (value: byte) : BusState =
    Bus.write (Bus.write bus 0x8000us reg) 0x8001us value

[<Fact>]
let ``Mapper.create(95) は Namcot3425 case を返す`` () =
    match Mapper.create (mkM95Cart ()) with
    | Some(Namcot3425 _) -> ()
    | other -> failwithf "expected Namcot3425, got %A" other

[<Fact>]
let ``Bus(Mapper95): R0 bit5 が $2000 のミラー(CIRAM bank)を per-write で動的切替`` () =
    let cart = mkM95Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus

    let bus1 = selectData bus0 0uy 0x00uy
    ppuBus.Write(0x2000us, 0x11uy)
    ppuBus.Read(0x2000us) |> should equal 0x11uy

    // bit5=1 → CIRAM bank1
    let bus2 = selectData bus1 0uy 0x20uy
    ppuBus.Write(0x2000us, 0x22uy)
    ppuBus.Read(0x2000us) |> should equal 0x22uy

    let _ = selectData bus2 0uy 0x00uy
    ppuBus.Read(0x2000us) |> should equal 0x11uy

[<Fact>]
let ``Bus(Mapper95): (nt1,nt2)=(1,0) 水平反転が slot(1,1,0,0) で faithful`` () =
    let cart = mkM95Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus

    // R0 bit5=1 → slot0/1=bank1、R1 bit5=0 → slot2/3=bank0
    let bus1 = selectData bus0 0uy 0x20uy
    let _ = selectData bus1 1uy 0x00uy

    ppuBus.Write(0x2000us, 0xAAuy) // slot0 → bank1
    ppuBus.Write(0x2800us, 0xBBuy) // slot2 → bank0
    ppuBus.Read(0x2000us) |> should equal 0xAAuy
    ppuBus.Read(0x2400us) |> should equal 0xAAuy
    ppuBus.Read(0x2800us) |> should equal 0xBBuy
    ppuBus.Read(0x2C00us) |> should equal 0xBBuy

[<Fact>]
let ``SaveState(Mapper95): applyDto が動的ミラーの NT source を再 push（save-anywhere 復元）`` () =
    let cart = mkM95Cart ()

    let m1 =
        NesMachine.fromCartridge
            cart
            (Namcot3425
                { BankSelect = 0uy
                  Banks = [| 0x20uy; 0x00uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |] })

    (NesMachine.ppuBus m1).Write(0x2000us, 0x5Auy) // slot0=bank1
    (NesMachine.ppuBus m1).Write(0x2800us, 0xA5uy) // slot2=bank0

    let dto = SaveState.toDto m1

    let m2 = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)

    match SaveState.applyDto m2 dto with
    | Ok m3 ->
        (NesMachine.ppuBus m3).Read(0x2000us) |> should equal 0x5Auy
        (NesMachine.ppuBus m3).Read(0x2800us) |> should equal 0xA5uy
    | Error e -> failwithf "applyDto failed: %s" e
