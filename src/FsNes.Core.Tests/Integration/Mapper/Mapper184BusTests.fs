module FsNes.Core.Tests.Integration.Mapper.Mapper184BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 184
          PrgBanks = 2 // 2×16KB=32KB
          ChrBanks = 4 // 4×8KB=32KB（4KB バンクが 8 枚なので、上位窓の 4-7 が折り返さない）
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (32 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (32 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF))
      // レジスタへの書込が PRG RAM に落ちたら見えるように 8KB 積む
      PrgRam = Array.zeroCreate<byte> 0x2000 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(184) は Sunsoft1 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Sunsoft1 _) -> ()
    | other -> failwithf "expected Sunsoft1, got %A" other

[<Fact>]
let ``Bus(184): $6000 書込が CHR 4KB×2 窓として PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x62uy // 下位=2 / 上位=6

    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[8 * 0x400] // 4KB bank2 の先頭 1KB
    ppuBus.Read(0x0C00us) |> should equal cart.ChrRom.[11 * 0x400] // bank2 の最終 1KB
    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[24 * 0x400] // 4KB bank6 の先頭 1KB
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[27 * 0x400] // bank6 の最終 1KB

[<Fact>]
let ``Bus(184): 帯全域が単一レジスタ（$7FFF 書込も同じレジスタに効く）`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x7FFFus 0x05uy // 下位=5
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[20 * 0x400]

[<Fact>]
let ``Bus(184): power-on の上位窓は bank4（レジスタ未書込でも bit6 が立つ）`` () =
    let cart = mkCart ()
    let _, ppuBus = mkBus cart
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[0]
    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[16 * 0x400] // 4KB bank4

[<Fact>]
let ``Bus(184): bit6=0 で書いても上位窓は bank4 以上のまま`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x00uy
    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[16 * 0x400] // bank4

[<Fact>]
let ``Bus(184): $6000 帯の書込は PRG RAM に落ちない`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x73uy
    let _ = Bus.write bus0 0x7FFFus 0x73uy

    cart.PrgRam |> Array.forall (fun b -> b = 0uy) |> should equal true

[<Fact>]
let ``Bus(184): PRG は書込でも動かない（切替レジスタ無し）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x6000us 0x73uy
    let bus2 = Bus.write bus1 0x8000us 0x73uy

    let _, v8 = Bus.read bus2 0x8000us
    let _, vC = Bus.read bus2 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 2uy
