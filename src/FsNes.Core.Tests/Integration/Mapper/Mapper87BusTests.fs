module FsNes.Core.Tests.Integration.Mapper.Mapper87BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

/// 86 は 32KB 単位で PRG を切り替えるので、切り替えが見えるように prgKb に 64 を渡す。87 は PRG 固定なので 32。
let private mkCartOf mapper prgKb =
    { Header =
        { Mapper = mapper
          PrgBanks = prgKb / 16
          ChrBanks = 4 // 4×8KB=32KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (prgKb * 1024) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号
      ChrRom = Array.init (32 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      // レジスタへの書込が PRG RAM に落ちたら見えるように 8KB 積む
      PrgRam = Array.zeroCreate<byte> 0x2000 }

let private mkCart mapper = mkCartOf mapper 32

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(87) は JalecoJfxx case を返す`` () =
    match Mapper.create (mkCart 87) with
    | Some(JalecoJfxx _) -> ()
    | other -> failwithf "expected JalecoJfxx, got %A" other

[<Fact>]
let ``Bus(87): $6000 への書込が CHR 8KB 窓として PpuBus に反映される`` () =
    let cart = mkCart 87
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x01uy // bit0 と bit1 が入れ替わって bank2

    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[16 * 0x400] // bank2 の先頭 1KB
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[23 * 0x400] // bank2 の最終 1KB

[<Fact>]
let ``Bus(87): 帯全域が単一レジスタ（$7FFF 書込も同じレジスタに効く）`` () =
    let cart = mkCart 87
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x7FFFus 0x02uy // bank1
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[8 * 0x400]

[<Fact>]
let ``Bus(87): ビット入替が実配線でも効く（1→bank2 / 2→bank1）`` () =
    let cart = mkCart 87
    let bus0, ppuBus = mkBus cart

    let bus1 = Bus.write bus0 0x6000us 0x01uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[16 * 0x400] // bank2

    let _ = Bus.write bus1 0x6000us 0x02uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[8 * 0x400] // bank1

[<Fact>]
let ``Bus(87): $6000 帯の書込は PRG RAM に落ちない`` () =
    let cart = mkCart 87
    let bus0, _ = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x03uy
    let _ = Bus.write bus0 0x7FFFus 0x03uy

    cart.PrgRam |> Array.forall (fun b -> b = 0uy) |> should equal true

[<Fact>]
let ``Bus(87): PRG は書込でも動かない（切替レジスタ無し）`` () =
    let bus0, _ = mkBus (mkCart 87)
    let bus1 = Bus.write bus0 0x6000us 0x03uy
    let bus2 = Bus.write bus1 0x8000us 0x03uy

    let _, v8 = Bus.read bus2 0x8000us
    let _, vC = Bus.read bus2 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 2uy

[<Fact>]
let ``Bus(86): JF-13 の PRG と CHR の banking が効く`` () =
    let cart = mkCartOf 86 64 // 32KB バンク 2 枚
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0x6000us 0x12uy // PRG bank1(bits5-4) + CHR bank2(bits1-0)

    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 4uy // 8KB 単位の番号
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[16 * 0x400] // CHR bank2
