module FsNes.Core.Tests.Integration.Mapper.Mapper33BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 33
          PrgBanks = (128 * 1024) / (16 * 1024) // 8×16KB=128KB（爆笑!!人生劇場2 実サイズ）
          ChrBanks = (256 * 1024) / (8 * 1024) // 32×8KB=256KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号
      ChrRom = Array.init (256 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(33) は TaitoTc0190 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(TaitoTc0190 _) -> ()
    | other -> failwithf "expected TaitoTc0190, got %A" other

[<Fact>]
let ``Bus(TC0190): $8000/$8001 の PRG select が Bus.read に反映される`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 5uy
    let bus2 = Bus.write bus1 0x8001us 9uy
    let _, v8 = Bus.read bus2 0x8000us
    let _, vA = Bus.read bus2 0xA000us
    v8 |> should equal 5uy
    vA |> should equal 9uy

[<Fact>]
let ``Bus(TC0190): power-on 直後の $C000/$E000 が最終2バンク`` () =
    let bus0, _ = mkBus (mkCart ())
    let _, vC = Bus.read bus0 0xC000us
    let _, vE = Bus.read bus0 0xE000us
    let _, vF = Bus.read bus0 0xFFFFus
    vC |> should equal 14uy
    vE |> should equal 15uy
    vF |> should equal 15uy

[<Fact>]
let ``Bus(TC0190): $8000 の bit6(mirror) を PRG バンク番号に巻き込まない`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 0x45uy // mirror=H + bank5
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 5uy

[<Fact>]
let ``Bus(TC0190): decode=addr&0xA003 ゆえ $C000 書込も PRG bank0 に作用する`` () =
    // $C000 & 0xA003 = 0x8000
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xC000us 6uy
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 6uy

[<Fact>]
let ``Bus(TC0190): $8002/$8003 の CHR 2KB select が PpuBus に反映される（1KB×2 へ展開）`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0x8002us 3uy // 1KB bank 6,7
    let _ = Bus.write bus1 0x8003us 10uy // 1KB bank 20,21
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[6 * 0x400]
    ppuBus.Read(0x0400us) |> should equal cart.ChrRom.[7 * 0x400]
    ppuBus.Read(0x0800us) |> should equal cart.ChrRom.[20 * 0x400]
    ppuBus.Read(0x0C00us) |> should equal cart.ChrRom.[21 * 0x400]

[<Fact>]
let ``Bus(TC0190): $A000-$A003 の CHR 1KB select が PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    let _ =
        [ 0xA000us, 100uy; 0xA001us, 101uy; 0xA002us, 102uy; 0xA003us, 103uy ]
        |> List.fold (fun bus (addr, v) -> Bus.write bus addr v) bus0

    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[100 * 0x400]
    ppuBus.Read(0x1400us) |> should equal cart.ChrRom.[101 * 0x400]
    ppuBus.Read(0x1800us) |> should equal cart.ChrRom.[102 * 0x400]
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[103 * 0x400]

[<Fact>]
let ``Bus(TC0190): $8000 bit6 のミラー切替が PpuBus に反映される`` () =
    let bus0, ppuBus = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 0x00uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy
    let _ = Bus.write bus1 0x8000us 0x40uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(TC0190): $8001 書込ではミラーが変わらない（bit6 は PRG bank1 の一部でない）`` () =
    let bus0, ppuBus = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x8000us 0x40uy // Horizontal
    let _ = Bus.write bus1 0x8001us 0x00uy
    ppuBus.Write(0x2000us, 0x55uy)
    ppuBus.Read(0x2400us) |> should equal 0x55uy
