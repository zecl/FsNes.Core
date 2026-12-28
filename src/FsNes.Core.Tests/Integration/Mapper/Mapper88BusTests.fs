module FsNes.Core.Tests.Integration.Mapper.Mapper88BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 88
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 16 // 16×8KB=128KB（第2 64KB がある容量）
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x400)) // 各 1KB バンク=番号（0-127）
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

let private selectData (bus: BusState) (reg: byte) (value: byte) =
    let bus1 = Bus.write bus 0x8000us reg
    Bus.write bus1 0x8001us value

[<Fact>]
let ``Mapper.create(88) は Namco118 case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Namco118 _) -> ()
    | other -> failwithf "expected Namco118, got %A" other

[<Fact>]
let ``Bus(88): PRG R6 が $8000 窓・R7 が $A000 窓を選ぶ（206 同一）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let bus1 = selectData bus0 6uy 3uy
    let bus2 = selectData bus1 7uy 5uy
    let _, v8 = Bus.read bus2 0x8000us
    let _, vA = Bus.read bus2 0xA000us
    v8 |> should equal 3uy
    vA |> should equal 5uy

[<Fact>]
let ``Bus(88): PRG $C000 は secondLast 固定・$E000 は last 固定`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let _, vC = Bus.read bus0 0xC000us
    let _, vE = Bus.read bus0 0xE000us
    vC |> should equal 14uy // secondLast（16 バンク）
    vE |> should equal 15uy // last

[<Fact>]
let ``Bus(88): CHR R2-R5(右PT) は |0x40 で第2 64KB を引く`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = selectData bus0 2uy 1uy // R2=1 → (1|0x40)=0x41=65
    ppuBus.Read(0x1000us) |> should equal 65uy

[<Fact>]
let ``Bus(88): CHR R0(左PT) は &0x3F で第1 64KB を引く（bit6 落ちる）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = selectData bus0 0uy 0x44uy // R0=0x44 → &0x3F=4 → &0xFE=4
    ppuBus.Read(0x0000us) |> should equal 4uy

[<Fact>]
let ``Bus(88): ミラーはヘッダ固定（Vertical・4screen flag 無視）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = selectData bus0 0uy 0uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(88): ミラーはヘッダ固定（Horizontal）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    let _ = selectData bus0 0uy 0uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy
