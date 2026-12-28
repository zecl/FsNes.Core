module FsNes.Core.Tests.Integration.Mapper.Mapper70BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart mapper =
    { Header =
        { Mapper = mapper
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 16 // 16×8KB=128KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x4000))
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte ((i / 0x400) &&& 0xFF))
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(70) は Bandai74161 case を返す`` () =
    match Mapper.create (mkCart 70) with
    | Some(Bandai74161 _) -> ()
    | other -> failwithf "expected Bandai74161, got %A" other

[<Fact>]
let ``Bus(70): power-on は PRG bank0 + 最終固定`` () =
    let bus0, _ = mkBus (mkCart 70)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(70): $8000 が可変・$C000 は動かない`` () =
    let bus0, _ = mkBus (mkCart 70)
    let bus1 = Bus.write bus0 0x8000us 0x30uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 3uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(70): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart 70)
    let bus1 = Bus.write bus0 0xFFFFus 0x20uy
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 2uy

[<Fact>]
let ``Bus(70): CHR 8KB 窓が PpuBus に反映される`` () =
    let cart = mkCart 70
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x8000us 0x05uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[5 * 0x2000]
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[5 * 0x2000 + 7 * 0x400]

[<Fact>]
let ``Bus(70): 実 ROM が書く値でも PRG4 と CHR15 に分かれる`` () =
    // ポケットザウルスが書く $4F
    let cart = mkCart 70
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0x8000us 0x4Fuy
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 4uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[15 * 0x2000]

[<Fact>]
let ``Bus(70): ミラーは header 固定（bit7 を書いても変わらない）`` () =
    let bus0, ppuBus = mkBus (mkCart 70)
    let _ = Bus.write bus0 0x8000us 0x80uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2400us) |> should equal 0x33uy

[<Fact>]
let ``Bus(152): bit7 で 1 画面ミラーが切り替わる`` () =
    let bus0, ppuBus = mkBus (mkCart 152)

    // bit7=0 → 1 画面 A
    let bus1 = Bus.write bus0 0x8000us 0x00uy
    ppuBus.Write(0x2000us, 0x55uy)
    ppuBus.Read(0x2400us) |> should equal 0x55uy
    ppuBus.Read(0x2800us) |> should equal 0x55uy
    ppuBus.Read(0x2C00us) |> should equal 0x55uy

    // bit7=1 → 1 画面 B
    let _ = Bus.write bus1 0x8000us 0x80uy
    ppuBus.Write(0x2000us, 0x66uy)
    ppuBus.Read(0x2C00us) |> should equal 0x66uy

[<Fact>]
let ``Bus(152): power-on から 1 画面ミラー（header 水平を無視する）`` () =
    let _, ppuBus = mkBus (mkCart 152)
    ppuBus.Write(0x2000us, 0x77uy)
    ppuBus.Read(0x2800us) |> should equal 0x77uy // header の Horizontal なら別 bank
