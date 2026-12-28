module FsNes.Core.Tests.Integration.Mapper.Mapper180BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 180
          PrgBanks = 8 // 8×16KB=128KB（Crazy Climber の実サイズ）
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
let ``Mapper.create(180) は Uxrom180 case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Uxrom180 _) -> ()
    | other -> failwithf "expected Uxrom180, got %A" other

[<Fact>]
let ``Bus(180): power-on 直後は両窓とも bank0`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    let _, vF = Bus.read bus0 0xFFFFus
    v8 |> should equal 0uy
    vC |> should equal 0uy
    vF |> should equal 0uy

[<Fact>]
let ``Bus(180): $C000 が可変・$8000 は bank0 固定（UxROM とも 97 とも逆）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x05uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 5uy

[<Fact>]
let ``Bus(180): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0xFFFFus 0x06uy
    let _, vC = Bus.read bus1 0xC000us
    vC |> should equal 6uy

[<Fact>]
let ``Bus(180): 上位ビットを PRG バンクに巻き込まない（3bit マスク）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x8000us 0x0Duy // 0x0D & 0x07 = 5
    let _, vC = Bus.read bus1 0xC000us
    vC |> should equal 5uy

[<Fact>]
let ``Bus(180): ミラーはヘッダ固定（レジスタ書込で変わらない・Vertical）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0x07uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(180): ミラーはヘッダ固定（Horizontal）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let _ = Bus.write bus0 0x8000us 0x07uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(180): CHR-RAM は書き換えられる（書込で CHR の窓は動かない）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0x07uy
    ppuBus.Write(0x0000us, 0x77uy)
    ppuBus.Write(0x1FFFus, 0x88uy)
    ppuBus.Read(0x0000us) |> should equal 0x77uy
    ppuBus.Read(0x1FFFus) |> should equal 0x88uy
