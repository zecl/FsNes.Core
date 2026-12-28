module FsNes.Core.Tests.Integration.Mapper.Mapper72BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 72
          PrgBanks = 8
          ChrBanks = 16
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x4000))
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x2000))
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(72) は JalecoJf17 case を返す`` () =
    match Mapper.create (mkCart Horizontal) with
    | Some(JalecoJf17 _) -> ()
    | other -> failwithf "expected JalecoJf17, got %A" other

[<Fact>]
let ``Bus(72): power-on 直後は $8000=bank0 / $C000=最終`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(72): bit7 が 0→1 になったときだけ PRG を取り込む（連続 bit7=1 では不変）`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0x8000us 0x85uy // 0→1 なので PRG=5
    let _, a = Bus.read bus1 0x8000us
    a |> should equal 5uy
    let bus2 = Bus.write bus1 0x8000us 0x82uy // 1 のままなので 5 のまま
    let _, b = Bus.read bus2 0x8000us
    b |> should equal 5uy
    let bus3 = Bus.write bus2 0x8000us 0x00uy
    let bus4 = Bus.write bus3 0x8000us 0x82uy // 0→1 なので PRG=2
    let _, c = Bus.read bus4 0x8000us
    c |> should equal 2uy

[<Fact>]
let ``Bus(72): enable なし（bit7=0）書き込みは PRG 不変`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0x8000us 0x85uy
    let bus2 = Bus.write bus1 0x8000us 0x03uy
    let _, v = Bus.read bus2 0x8000us
    v |> should equal 5uy

[<Fact>]
let ``Bus(72): CHR は bit6 edge で 4bit 切替（PPU $0000 が選択バンク）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0x8000us 0x4Fuy // bit6=1 → CHR=15
    ppuBus.Read(0x0000us) |> should equal 15uy
    let bus2 = Bus.write bus1 0x8000us 0x00uy
    Bus.write bus2 0x8000us 0x45uy |> ignore // bit6=1 → CHR=5
    ppuBus.Read(0x0000us) |> should equal 5uy

[<Fact>]
let ``Bus(72): レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let bus0, _ = mkBus (mkCart Horizontal)
    let bus1 = Bus.write bus0 0xFFFFus 0x86uy // PRG=6
    let _, v = Bus.read bus1 0x8000us
    v |> should equal 6uy

[<Fact>]
let ``Bus(72): ミラーはヘッダ固定（Vertical・hardwired）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0xC0uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy
