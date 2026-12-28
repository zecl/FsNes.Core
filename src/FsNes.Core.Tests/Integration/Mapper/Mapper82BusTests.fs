module FsNes.Core.Tests.Integration.Mapper.Mapper82BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 82
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 32 // 32×8KB=256KB
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (256 * 0x400) (fun i -> byte ((i / 0x400) &&& 0xFF))
      PrgRam = Array.zeroCreate<byte> 0x2000 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(82) は TaitoX1017 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(TaitoX1017 _) -> ()
    | other -> failwithf "expected TaitoX1017, got %A" other

[<Fact>]
let ``Bus(82): power-on は 3 窓 bank0 + $E000 最終固定`` () =
    let bus0, _ = mkBus (mkCart ())
    let _, v8 = Bus.read bus0 0x8000us
    let _, vE = Bus.read bus0 0xE000us
    v8 |> should equal 0uy
    vE |> should equal 15uy

[<Fact>]
let ``Bus(82): PRG バンクは value >>> 2 で解決される`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x7EFAus 0x0Cuy // → bank3
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 3uy

[<Fact>]
let ``Bus(82): $7EFA/$7EFB/$7EFC が 3 窓に対応する`` () =
    let bus0, _ = mkBus (mkCart ())

    let bus =
        [ 0x7EFAus, 0x08uy; 0x7EFBus, 0x0Cuy; 0x7EFCus, 0x10uy ]
        |> List.fold (fun b (a, v) -> Bus.write b a v) bus0

    let _, v8 = Bus.read bus 0x8000us
    let _, vA = Bus.read bus 0xA000us
    let _, vC = Bus.read bus 0xC000us
    v8 |> should equal 2uy
    vA |> should equal 3uy
    vC |> should equal 4uy

[<Fact>]
let ``Bus(82): CHR 2KB×2 + 1KB×4 が PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    let bus =
        [ 0x7EF0us, 0x10uy; 0x7EF1us, 0x20uy; 0x7EF2us, 100uy; 0x7EF5us, 103uy ]
        |> List.fold (fun b (a, v) -> Bus.write b a v) bus0

    ignore bus
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[16 * 0x400]
    ppuBus.Read(0x0400us) |> should equal cart.ChrRom.[17 * 0x400]
    ppuBus.Read(0x0800us) |> should equal cart.ChrRom.[32 * 0x400]
    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[100 * 0x400]
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[103 * 0x400]

[<Fact>]
let ``Bus(82): A12 inversion で 2KB 窓と 1KB 窓が入れ替わる`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart

    let bus =
        [ 0x7EF0us, 0x10uy; 0x7EF2us, 100uy; 0x7EF6us, 0x02uy ]
        |> List.fold (fun b (a, v) -> Bus.write b a v) bus0

    ignore bus
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[100 * 0x400]
    ppuBus.Read(0x1000us) |> should equal cart.ChrRom.[16 * 0x400]

[<Fact>]
let ``Bus(82): 2KB 窓に奇数を書いても 2KB 境界へ丸められる`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x7EF0us 0x11uy
    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[16 * 0x400]
    ppuBus.Read(0x0400us) |> should equal cart.ChrRom.[17 * 0x400]

[<Fact>]
let ``Bus(82): $7EF6 bit0 のミラー切替が PpuBus に反映される`` () =
    let bus0, ppuBus = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0x7EF6us 0x01uy // Vertical
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy
    let _ = Bus.write bus1 0x7EF6us 0x00uy // Horizontal
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(82): 施錠中は書けず読みも open bus($FF)`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x6000us 0x5Auy

    let _, v = Bus.read bus1 0x6000us
    v |> should equal 0xFFuy
    cart.PrgRam.[0] |> should equal 0uy

[<Fact>]
let ``Bus(82): $CA で区画0 が解錠され read/write できる`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x7EF7us 0xCAuy
    let bus2 = Bus.write bus1 0x6000us 0x5Auy

    let _, v = Bus.read bus2 0x6000us
    v |> should equal 0x5Auy
    cart.PrgRam.[0] |> should equal 0x5Auy

[<Fact>]
let ``Bus(82): 区画ごとに独立して解錠される`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x7EF7us 0xCAuy // 区画0 のみ
    let bus2 = Bus.write bus1 0x6800us 0x11uy // 区画1（施錠中）
    let bus3 = Bus.write bus2 0x7000us 0x22uy // 区画2（施錠中）

    let _, v1 = Bus.read bus3 0x6800us
    let _, v2 = Bus.read bus3 0x7000us
    v1 |> should equal 0xFFuy
    v2 |> should equal 0xFFuy

    let bus4 = Bus.write bus3 0x7EF8us 0x69uy
    let bus5 = Bus.write bus4 0x7EF9us 0x84uy
    let bus6 = Bus.write bus5 0x6800us 0x11uy
    let bus7 = Bus.write bus6 0x7000us 0x22uy
    let _, v1b = Bus.read bus7 0x6800us
    let _, v2b = Bus.read bus7 0x7000us
    v1b |> should equal 0x11uy
    v2b |> should equal 0x22uy

[<Fact>]
let ``Bus(82): 解錠コードが違うと開かない`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x7EF8us 0xCAuy // 区画1 に区画0 のコード
    let bus2 = Bus.write bus1 0x6800us 0x77uy
    let _, v = Bus.read bus2 0x6800us
    v |> should equal 0xFFuy

[<Fact>]
let ``Bus(82): レジスタ帯と $7400-$7FFF は work RAM ではない（書いても RAM に入らない）`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x7EF7us 0xCAuy
    let bus2 = Bus.write bus1 0x7EF8us 0x69uy
    let bus3 = Bus.write bus2 0x7EF9us 0x84uy
    let bus4 = Bus.write bus3 0x7500us 0x99uy
    let _, v = Bus.read bus4 0x7500us
    v |> should equal 0xFFuy

    // $7500-$6000=0x1500
    cart.PrgRam.[0x1500] |> should equal 0uy

[<Fact>]
let ``Bus(82): work RAM は 5KB 連続（末尾 $73FF まで）`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart

    let bus =
        [ 0x7EF7us, 0xCAuy; 0x7EF8us, 0x69uy; 0x7EF9us, 0x84uy ]
        |> List.fold (fun b (a, v) -> Bus.write b a v) bus0

    let bus2 = Bus.write bus 0x73FFus 0xABuy
    let _, v = Bus.read bus2 0x73FFus
    v |> should equal 0xABuy
    cart.PrgRam.[0x13FF] |> should equal 0xABuy
