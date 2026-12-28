module FsNes.Core.Tests.Integration.Mapper.Mapper78BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 78
          PrgBanks = 8
          ChrBanks = 16
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x4000)) // 各 16KB PRG バンク=番号
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x2000)) // 各 8KB CHR バンク=番号
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(78) は JalecoJf16 case を返す`` () =
    match Mapper.create (mkCart Horizontal) with
    | Some(JalecoJf16 _) -> ()
    | other -> failwithf "expected JalecoJf16, got %A" other

[<Fact>]
let ``Bus(78): power-on 直後は $8000=bank0 / $C000=最終`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(78): $8000 可変・$C000 最終固定・PRG は bits2-0`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0x8000us 0x05uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 5uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(78): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0xFFFFus 0x06uy
    let _, v8 = Bus.read bus1 0x8000us
    v8 |> should equal 6uy

[<Fact>]
let ``Bus(78): CHR は bits7-4 で 8KB 切替（PPU $0000 が選択バンク）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0x8000us 0x50uy // CHR bank 5
    ppuBus.Read(0x0000us) |> should equal 5uy
    Bus.write bus1 0x8000us 0xA0uy |> ignore // CHR bank 10
    ppuBus.Read(0x0000us) |> should equal 10uy

[<Fact>]
let ``Bus(78): bit3=1 で Vertical（Holy Diver）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let _ = Bus.write bus0 0x8000us 0x08uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(78): bit3=0 で Horizontal（Holy Diver）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0x00uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

/// Damian Yerrick の test78 と同じ手順。バンク 0 は $2C00 に 1、$2000 に 0 の順、バンク 8 は逆の順で書き、
/// 両方のバンクで 4 枚のネームテーブルを読む。
let private test78 (sub: int option) =
    let cart = mkCart Horizontal

    let bus0, ppuBus =
        mkBus
            { cart with
                Header = { cart.Header with Submapper = sub } }

    let read4 () =
        [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ] |> List.map ppuBus.Read

    let b = Bus.write bus0 0xFFFFus 0x00uy
    ppuBus.Write(0x2C00us, 1uy)
    ppuBus.Write(0x2000us, 0uy)
    let b = Bus.write b 0xFFFFus 0x08uy
    ppuBus.Write(0x2000us, 0uy)
    ppuBus.Write(0x2C00us, 1uy)
    let b = Bus.write b 0xFFFFus 0x00uy
    let first = read4 ()
    Bus.write b 0xFFFFus 0x08uy |> ignore
    first @ read4 ()

[<Fact>]
let ``Bus(78): submapper 1（宇宙船コスモキャリア）は 1 画面の A と B を切り替える`` () =
    test78 (Some 1) |> should equal [ 0uy; 0uy; 0uy; 0uy; 1uy; 1uy; 1uy; 1uy ]

[<Fact>]
let ``Bus(78): submapper 3 は横と縦を切り替える`` () =
    test78 (Some 3) |> should equal [ 0uy; 0uy; 1uy; 1uy; 0uy; 1uy; 0uy; 1uy ]
