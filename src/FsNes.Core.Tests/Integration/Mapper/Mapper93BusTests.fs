module FsNes.Core.Tests.Integration.Mapper.Mapper93BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 93
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 0 // CHR-RAM
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(93) は Sunsoft2 case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Sunsoft2 _) -> ()
    | other -> failwithf "expected Sunsoft2, got %A" other

[<Fact>]
let ``Bus(93): power-on 直後は $8000=bank0 / $C000=最終`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    let _, vF = Bus.read bus0 0xFFFFus
    v8 |> should equal 0uy
    vC |> should equal 7uy
    vF |> should equal 7uy

[<Fact>]
let ``Bus(93): $8000 が可変・$C000 は最終固定（UxROM 同型）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x50uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 5uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(93): PRG bank は bits6-4（(value>>4)&0x07）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x60uy // (0x60>>4)&7 = 6
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 6uy

[<Fact>]
let ``Bus(93): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0xFFFFus 0x70uy
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 7uy

[<Fact>]
let ``Bus(93): ミラーはヘッダ固定（Vertical）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0x71uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(93): ミラーはヘッダ固定（Horizontal）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let _ = Bus.write bus0 0x8000us 0x71uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(93): CHR-RAM は書き換えられる（バンク切替レジスタ無し）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0x71uy // E=1（CHR enable）
    ppuBus.Write(0x0000us, 0x77uy)
    ppuBus.Write(0x1FFFus, 0x88uy)
    ppuBus.Read(0x0000us) |> should equal 0x77uy
    ppuBus.Read(0x1FFFus) |> should equal 0x88uy
