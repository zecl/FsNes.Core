module FsNes.Core.Tests.Integration.Mapper.Mapper232BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 232
          PrgBanks = 16 // 256KB
          ChrBanks = 0 // CHR-RAM
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (16 * 0x4000) (fun i -> byte (i / 0x4000)) // 各 16KB=番号(0-15)
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(232) は Bf9096 case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Bf9096 _) -> ()
    | other -> failwithf "expected Bf9096, got %A" other

[<Fact>]
let ``Bus(232): $8000 で block・$C000 で page を切替（可変窓=(block<<2)|page）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x10uy // block=(0x10>>3)&3=2
    let bus2 = Bus.write bus1 0xC000us 0x01uy // page=1
    let _, v8 = Bus.read bus2 0x8000us
    v8 |> should equal 9uy // (2<<2)|1

[<Fact>]
let ``Bus(232): 固定窓 $C000 は block 内 page3（block 切替で追従）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x18uy // block=3
    let _, vC = Bus.read bus1 0xC000us
    vC |> should equal 15uy // (3<<2)|3

[<Fact>]
let ``Bus(232): power-on は block0/page0（$8000=bank0 / $C000=bank3）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    v8 |> should equal 0uy // (0<<2)|0
    vC |> should equal 3uy // (0<<2)|3

[<Fact>]
let ``Bus(232): ミラーはヘッダ固定（Vertical）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(232): CHR-RAM は書き換えられる（バンク切替なし）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    ppuBus.Write(0x0000us, 0x77uy)
    ppuBus.Read(0x0000us) |> should equal 0x77uy
