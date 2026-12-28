module FsNes.Core.Tests.Integration.Mapper.Mapper34BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 34
          PrgBanks = 4 // 64KB
          ChrBanks = 8 // 64KB CHR-ROM
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (4 * 0x4000) (fun i -> byte (i / 0x8000)) // 各 32KB=番号(0,1)
      ChrRom = Array.init (8 * 0x2000) (fun i -> byte (i / 0x1000)) // 各 4KB=番号(0-15)
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(34) は Nina001 case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Nina001 _) -> ()
    | other -> failwithf "expected Nina001, got %A" other

[<Fact>]
let ``Bus(34): $7FFD で PRG 32KB bank 切替`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x7FFDus 1uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vF = Bus.read bus1 0xFFFFus
    v8 |> should equal 1uy
    vF |> should equal 1uy

[<Fact>]
let ``Bus(34): $7FFE/$7FFF で CHR 4KB 窓を独立切替`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x7FFEus 3uy // $0000 窓
    let _ = Bus.write bus1 0x7FFFus 7uy // $1000 窓
    ppuBus.Read(0x0000us) |> should equal 3uy
    ppuBus.Read(0x1000us) |> should equal 7uy

[<Fact>]
let ``Bus(34): レジスタ $7FFD-$7FFF は PRG-RAM にオーバーレイ（read で最後の書込値）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x7FFDus 0x01uy
    let bus2 = Bus.write bus1 0x7FFEus 0x03uy
    let bus3 = Bus.write bus2 0x7FFFus 0x07uy
    let _, v7FFD = Bus.read bus3 0x7FFDus
    let _, v7FFE = Bus.read bus3 0x7FFEus
    let _, v7FFF = Bus.read bus3 0x7FFFus
    v7FFD |> should equal 0x01uy
    v7FFE |> should equal 0x03uy
    v7FFF |> should equal 0x07uy

[<Fact>]
let ``Bus(34): $6000-$7FFC は通常 PRG-RAM`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = Bus.write bus0 0x6000us 0x42uy
    let _, v = Bus.read bus1 0x6000us
    v |> should equal 0x42uy

[<Fact>]
let ``Bus(34): ミラーはヘッダ固定（Vertical）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(34): ミラーはヘッダ固定（Horizontal）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(34): BNROM は $8000-$FFFF への書き込みでバンクが変わり、$7FFD では変わらない`` () =
    let nina = mkCart Vertical

    let cart =
        { nina with
            Header = { nina.Header with ChrBanks = 0 }
            PrgRom = Array.init (4 * 0x4000) (fun i -> if i % 0x8000 = 0x10 then 0xFFuy else byte (i / 0x8000))
            ChrRom = Array.zeroCreate 0x2000 }

    let bus, _ = mkBus cart
    let bus = Bus.write bus 0x7FFDus 1uy
    snd (Bus.read bus 0x8000us) |> should equal 0uy
    let bus = Bus.write bus 0x8010us 1uy
    snd (Bus.read bus 0x8000us) |> should equal 1uy
    snd (Bus.read bus 0xFFFFus) |> should equal 1uy

let private bnromImage (flags7: byte) (byte8: byte) (byte10: byte) =
    Array.append
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           4uy
           0uy
           0x20uy
           flags7
           byte8
           0uy
           byte10
           (if byte8 = 0uy then 0uy else 0x07uy)
           0uy
           0uy
           0uy
           0uy |]
        (Array.zeroCreate (4 * 0x4000))

let private parseCart (image: byte[]) =
    match INes.parse image with
    | Ok cart -> cart
    | Error e -> failwithf "%A" e

[<Fact>]
let ``Bus(34): NES 2.0 の BNROM は、ヘッダーが宣言した PRG RAM を $6000 に付ける`` () =
    let cart = parseCart (bnromImage 0x28uy 0x20uy 0x07uy)
    cart.PrgRam.Length |> should equal 0x2000
    let bus, _ = mkBus cart
    let bus = Bus.write bus 0x6000us 0x5Auy
    let bus = Bus.write bus 0x7FFFus 0xA5uy
    snd (Bus.read bus 0x6000us) |> should equal 0x5Auy
    snd (Bus.read bus 0x7FFFus) |> should equal 0xA5uy

[<Theory>]
[<InlineData(0x20uy, 0x00uy, 0x07uy)>]
[<InlineData(0x28uy, 0x20uy, 0x00uy)>]
let ``Bus(34): iNES 1 か PRG RAM を宣言しない NES 2.0 の BNROM には $6000 に RAM が無い`` (flags7: byte, byte8: byte, byte10: byte) =
    let cart = parseCart (bnromImage flags7 byte8 byte10)
    cart.PrgRam.Length |> should equal 0

[<Fact>]
let ``Bus(34): NES 2.0 の BNROM が 4K の PRG RAM を宣言したら、$7000 は $6000 の折り返しになる`` () =
    let cart = parseCart (bnromImage 0x28uy 0x20uy 0x06uy)
    cart.PrgRam.Length |> should equal 0x1000
    let bus, _ = mkBus cart
    let bus = Bus.write bus 0x6000us 0x11uy
    let bus = Bus.write bus 0x7FFFus 0x22uy
    snd (Bus.read bus 0x7000us) |> should equal 0x11uy
    snd (Bus.read bus 0x6FFFus) |> should equal 0x22uy
    Bus.peek bus 0x7000us |> should equal 0x11uy
