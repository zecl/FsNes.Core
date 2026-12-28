module FsNes.Core.Tests.Integration.Mapper.Mapper97BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 97
          PrgBanks = 16 // 16×16KB=256KB
          ChrBanks = 0 // CHR-RAM
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (16 * 0x4000) (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(97) は IremTamS1 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(IremTamS1 _) -> ()
    | other -> failwithf "expected IremTamS1, got %A" other

[<Fact>]
let ``Bus(97): power-on 直後は両窓とも最終バンク`` () =
    let bus0, _ = mkBus (mkCart ())
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    let _, vF = Bus.read bus0 0xFFFFus
    v8 |> should equal 15uy
    vC |> should equal 15uy
    vF |> should equal 15uy

[<Fact>]
let ``Bus(97): $C000 が可変・$8000 は最終バンク固定（UxROM と逆）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 0x89uy // bank9 + Vertical
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 15uy
    vC |> should equal 9uy

[<Fact>]
let ``Bus(97): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xFFFFus 0x8Euy
    let _, vC = Bus.read bus1 0xC000us
    vC |> should equal 14uy

[<Fact>]
let ``Bus(97): ミラー用の上位ビットを PRG バンクに巻き込まない`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 0x8Euy // 実 ROM が書く値
    let _, vC = Bus.read bus1 0xC000us
    vC |> should equal 14uy

[<Fact>]
let ``Bus(97): bits7-6=10 で Vertical になる（実 ROM が書く値）`` () =
    // 快傑ヤンチャ丸はヘッダーが Horizontal で、起動直後に $80 を書いて縦にする
    let bus0, ppuBus = mkBus (mkCart ())
    let _ = Bus.write bus0 0x8000us 0x80uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(97): bits7-6=01 で Horizontal になる`` () =
    let bus0, ppuBus = mkBus (mkCart ())
    let _ = Bus.write bus0 0x8000us 0x40uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(97): bits7-6=00/11 で 1 画面ミラーになる`` () =
    let bus0, ppuBus = mkBus (mkCart ())

    let _ = Bus.write bus0 0x8000us 0x00uy // 1 画面下位
    ppuBus.Write(0x2000us, 0x55uy)
    ppuBus.Read(0x2400us) |> should equal 0x55uy
    ppuBus.Read(0x2800us) |> should equal 0x55uy
    ppuBus.Read(0x2C00us) |> should equal 0x55uy

    let _ = Bus.write bus0 0x8000us 0xC0uy // 1 画面上位
    ppuBus.Write(0x2000us, 0x66uy)
    ppuBus.Read(0x2400us) |> should equal 0x66uy
    ppuBus.Read(0x2C00us) |> should equal 0x66uy

[<Fact>]
let ``Bus(97): CHR-RAM は書き換えられる（バンク切替レジスタ無し）`` () =
    let bus0, ppuBus = mkBus (mkCart ())
    let _ = Bus.write bus0 0x8000us 0xFFuy
    ppuBus.Write(0x0000us, 0x77uy)
    ppuBus.Write(0x1FFFus, 0x88uy)
    ppuBus.Read(0x0000us) |> should equal 0x77uy
    ppuBus.Read(0x1FFFus) |> should equal 0x88uy
