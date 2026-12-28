module FsNes.Core.Tests.Integration.Mapper.Mapper228BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkAddr (mirrorH: bool) (chip: int) (page: int) (size16: bool) (chrHi: int) : uint16 =
    let m = if mirrorH then 0x2000 else 0
    let c = (chip &&& 0x03) <<< 11
    let p = (page &&& 0x1F) <<< 6
    let s = if size16 then 0x20 else 0
    let ch = chrHi &&& 0x0F
    uint16 (0x8000 ||| m ||| c ||| p ||| s ||| ch)

let private mkCart () =
    { Header =
        { Mapper = 228
          PrgBanks = 96
          ChrBanks = 64
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (96 * 0x4000) (fun i -> byte (i / 0x4000))
      ChrRom = Array.init (64 * 0x2000) (fun i -> byte (i / 0x2000))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus () =
    let cart = mkCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(228) は Action52 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Action52 _) -> ()
    | other -> failwithf "expected Action52, got %A" other

[<Fact>]
let ``Bus(228): power-on は $8000=bank0 / $C000=bank1`` () =
    let bus0, _ = mkBus ()
    let _, v8 = Bus.read bus0 0x8000us
    let _, vC = Bus.read bus0 0xC000us
    v8 |> should equal 0uy
    vC |> should equal 1uy

[<Fact>]
let ``Bus(228): アドレス書き込みで PRG 32KB 連続切替`` () =
    // chip=0 page=4 → bank 4 と 5
    let bus0, _ = mkBus ()
    let bus1 = Bus.write bus0 (mkAddr false 0 4 false 0) 0uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 4uy
    vC |> should equal 5uy

[<Fact>]
let ``Bus(228): chip3 は物理 idx2（bank 64/65）`` () =
    let bus0, _ = mkBus ()
    let bus1 = Bus.write bus0 (mkAddr false 3 0 false 0) 0uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 64uy
    vC |> should equal 65uy

[<Fact>]
let ``Bus(228): bit5=1 は同一 16KB を両窓`` () =
    let bus0, _ = mkBus ()
    let bus1 = Bus.write bus0 (mkAddr false 0 7 true 0) 0uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 7uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(228): bit13=1 で Horizontal ミラー`` () =
    let bus0, ppuBus = mkBus ()
    ppuBus.Write(0x2000us, 0x11uy)
    ppuBus.Read(0x2800us) |> should equal 0x11uy

    let bus1 = Bus.write bus0 (mkAddr true 0 0 false 0) 0uy

    match bus1.Mapper with
    | Action52 s -> s.Mirror |> should equal Horizontal
    | other -> failwithf "expected Action52, got %A" other

[<Fact>]
let ``Bus(228): CHR バンクは addr 上位4bit + value 下位2bit`` () =
    // chrHi=1 value=2 → (1<<2)|2=6。CHR-ROM は 8KB ごとにバンク番号が入っている
    let bus0, ppuBus = mkBus ()
    let bus1 = Bus.write bus0 (mkAddr false 0 0 false 1) 0x02uy
    ppuBus.Read(0x0000us) |> should equal 6uy

[<Fact>]
let ``Bus(228): chip2 を選ぶと PRG は open bus になり、chip0 に戻すと読める`` () =
    let bus0, _ = mkBus ()
    let bus1 = Bus.write bus0 (mkAddr false 2 0 false 0) 0uy
    let _, v = Bus.read bus1 0x9234us
    v |> should equal 0x92uy
    let bus2 = Bus.write bus1 (mkAddr false 0 4 false 0) 0uy
    let _, v' = Bus.read bus2 0x8000us
    v' |> should equal 4uy
