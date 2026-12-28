module FsNes.Core.Tests.Integration.Mapper.Mapper118BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Emulator

let private mkCart () =
    { Header =
        { Mapper = 118
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x400))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

let private selectData (bus: BusState) (reg: byte) (value: byte) : BusState =
    Bus.write (Bus.write bus 0x8000us reg) 0x8001us value

[<Fact>]
let ``Mapper.create(118) は TxSRom case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(TxSRom _) -> ()
    | other -> failwithf "expected TxSRom, got %A" other

[<Fact>]
let ``Bus(118): CHR mode0 で R0 bit7 が slot0/1、R1 bit7 が slot2/3 の NT を per-write 切替`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    let bus1 = selectData bus0 0x00uy 0x80uy // R0, bit7=1
    let bus2 = selectData bus1 0x01uy 0x00uy // R1, bit7=0

    ppuBus.Write(0x2000us, 0xAAuy) // slot0 → bank1
    ppuBus.Write(0x2800us, 0xBBuy) // slot2 → bank0
    ppuBus.Read(0x2000us) |> should equal 0xAAuy
    ppuBus.Read(0x2400us) |> should equal 0xAAuy
    ppuBus.Read(0x2800us) |> should equal 0xBBuy
    ppuBus.Read(0x2C00us) |> should equal 0xBBuy

    let _ = selectData bus2 0x00uy 0x00uy
    ppuBus.Read(0x2000us) |> should equal 0xBBuy // bank0

[<Fact>]
let ``Bus(118): CHR mode1 で R2-R5 bit7 が slot0-3 を個別に駆動`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    // 0x82 = bit7（CHR mode1）+ reg2
    let bus1 = Bus.write (Bus.write bus0 0x8000us 0x82uy) 0x8001us 0x80uy // R2 bit7=1
    let bus2 = Bus.write (Bus.write bus1 0x8000us 0x83uy) 0x8001us 0x00uy // R3 bit7=0

    ppuBus.Write(0x2000us, 0xCCuy) // slot0 → bank1
    ppuBus.Write(0x2400us, 0xDDuy) // slot1 → bank0
    ppuBus.Read(0x2000us) |> should equal 0xCCuy
    ppuBus.Read(0x2400us) |> should equal 0xDDuy

[<Fact>]
let ``Bus(118): $A000 ミラーレジスタは bypass（NT は bank の bit7 で決まるので無影響）`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    let bus1 = selectData bus0 0x00uy 0x80uy
    ppuBus.Write(0x2000us, 0x5Auy) // slot0=bank1
    let _ = Bus.write bus1 0xA000us 0x00uy
    ppuBus.Read(0x2000us) |> should equal 0x5Auy

[<Fact>]
let ``SaveState(118): applyDto が banking/IRQ/NT source を再 push（save-anywhere 復元）`` () =
    let cart = mkCart ()

    let m1 =
        NesMachine.fromCartridge
            cart
            (TxSRom
                { BankSelect = 0x00uy
                  Banks = [| 0x80uy; 0x00uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
                  Mirror = Vertical
                  PrgRamProtect = 0uy })

    (NesMachine.ppuBus m1).Write(0x2000us, 0x5Auy) // slot0
    (NesMachine.ppuBus m1).Write(0x2800us, 0xA5uy) // slot2

    let dto = SaveState.toDto m1
    let m2 = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)

    match SaveState.applyDto m2 dto with
    | Ok m3 ->
        (NesMachine.ppuBus m3).Read(0x2000us) |> should equal 0x5Auy
        (NesMachine.ppuBus m3).Read(0x2800us) |> should equal 0xA5uy
    | Error e -> failwithf "applyDto failed: %s" e

/// A12 を 1 回立ち上げる（M2 フィルタを越える low を置いてから）。
let private riseA12 (irq: Mmc3Irq) (pb: PpuBus) =
    pb.Read 0x0000us |> ignore
    irq.TickPpuMany 10
    pb.Read 0x1000us |> ignore

[<Fact>]
let ``Bus(118): PPU のパターンフェッチの A12 で IRQ カウンタが回る`` () =
    let cart = mkCart ()
    let m = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    let irq = NesMachine.mmc3Irq m
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC000us 3uy
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC001us 0uy
    let pb = NesMachine.ppuBus m
    pb.SuppressA12 <- false
    riseA12 irq pb
    irq.Snapshot().Counter |> should equal 3

[<Fact>]
let ``Bus(118): カウンタが 0 になると IRQ が立つ`` () =
    let cart = mkCart ()
    let m = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    let irq = NesMachine.mmc3Irq m
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC000us 1uy
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC001us 0uy
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xE001us 0uy
    let pb = NesMachine.ppuBus m
    pb.SuppressA12 <- false
    riseA12 irq pb
    irq.Pending |> should equal false
    riseA12 irq pb
    irq.Pending |> should equal true
