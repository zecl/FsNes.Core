module FsNes.Core.Tests.Integration.Mapper.Mapper86BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 86
          PrgBanks = (128 * 1024) / (16 * 1024) // 8×16KB=128KB
          ChrBanks = (64 * 1024) / (8 * 1024) // 8×8KB=64KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x8000)) // 各 32KB バンク=番号
      ChrRom = Array.init (64 * 1024) (fun i -> byte (i / 0x400)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(86) は JalecoJf13 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(JalecoJf13 _) -> ()
    | other -> failwithf "expected JalecoJf13, got %A" other

[<Fact>]
let ``Bus(JF-13): $6000 への PRG select が Bus.read に反映される`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x6000us 0x20uy // PRG bank2
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 2uy

[<Fact>]
let ``Bus(JF-13): $6000 の CHR select が PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x6000us 0x43uy // bit6 + bits1-0=3 → CHR bank7
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[7 * 0x2000]
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[7 * 0x2000 + 7 * 0x400]

[<Fact>]
let ``Bus(JF-13): PRG と CHR を 1 回の書き込みで同時に選ぶ`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0x6000us 0x31uy // PRG bank3 / CHR bank1
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 3uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[1 * 0x2000]

[<Fact>]
let ``Bus(JF-13): power-on 直後は PRG bank0`` () =
    let bus0, _ = mkBus (mkCart ())
    let _, v8 = Bus.read bus0 0x8000us
    let _, vF = Bus.read bus0 0xFFFFus
    v8 |> should equal 0uy
    vF |> should equal 0uy // 32KB の窓 1 つなので末尾も同じバンク

[<Fact>]
let ``Bus(JF-13): $7000 帯（ADPCM）書き込みが banking を壊さない`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0x6000us 0x31uy // PRG bank3 / CHR bank1
    let bus2 = Bus.write bus1 0x7000us 0xFFuy
    let _, v8 = Bus.read bus2 0x8000us
    v8 |> should equal 3uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[1 * 0x2000]

[<Fact>]
let ``Bus(JF-13): $6000-$7FFF は work RAM として読み書きできない（レジスタ帯が占有）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x6100us 0x5Auy
    bus1.DataBus <- 0x61uy
    let _, v = Bus.read bus1 0x6100us
    v |> should not' (equal 0x5Auy)
