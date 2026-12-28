module FsNes.Core.Tests.Integration.Mapper.Mapper13BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (mirror: NametableMirror) =
    { Header =
        { Mapper = 13
          PrgBanks = 2 // 32KB
          ChrBanks = 0 // CHR-RAM
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (2 * 0x4000) (fun i -> byte (i / 0x2000)) // 各 8KB=番号
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    // CPROM の CHR-RAM は 16KB
    let chrRamSize = if cart.Header.Mapper = 13 then 16384 else 8192
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror, chrRamSize)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(13) は Cprom case を返す`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Cprom _) -> ()
    | other -> failwithf "expected Cprom, got %A" other

[<Fact>]
let ``Bus(13): CHR-RAM 16KB の 4 ページを bank 切替で書き分け→読み分けできる`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)

    for bank in 0..3 do
        let _ = Bus.write bus0 0x8000us (byte bank)
        ppuBus.Write(0x1000us, byte (0x10 + bank))

    for bank in 0..3 do
        let _ = Bus.write bus0 0x8000us (byte bank)
        ppuBus.Read(0x1000us) |> should equal (byte (0x10 + bank))

[<Fact>]
let ``Bus(13): $0000-$0FFF は bank0 固定（$1000 窓の bank 切替で不変）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    let _ = Bus.write bus0 0x8000us 0uy
    ppuBus.Write(0x0000us, 0x55uy)
    let _ = Bus.write bus0 0x8000us 3uy
    ppuBus.Read(0x0000us) |> should equal 0x55uy

[<Fact>]
let ``Bus(13): CHR-RAM 16KB が SnapshotChr/LoadChr で往復ロスレス`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)

    for bank in 0..3 do
        let _ = Bus.write bus0 0x8000us (byte bank)
        ppuBus.Write(0x1000us, byte (0xA0 + bank))

    let snap = ppuBus.SnapshotChr()
    snap.Length |> should equal 16384

    let ppuBus2 = PpuBus(Array.zeroCreate<byte> 0, Vertical, 16384)
    ppuBus2.LoadChr(snap)

    for bank in 0..3 do
        ppuBus2.SetChrBanks(Mapper13.chrBankOffsets { ChrBank = bank })
        ppuBus2.Read(0x1000us) |> should equal (byte (0xA0 + bank))

[<Fact>]
let ``Bus(13): PRG 32KB 固定（$8000=先頭 / $FFFF=末尾）`` () =
    let bus0, _ = mkBus (mkCart Vertical)
    let _, v8 = Bus.read bus0 0x8000us
    let _, vF = Bus.read bus0 0xFFFFus
    v8 |> should equal 0uy
    vF |> should equal 3uy

[<Fact>]
let ``Bus(13): ミラーはヘッダ固定（Vertical）`` () =
    let bus0, ppuBus = mkBus (mkCart Vertical)
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy

[<Fact>]
let ``Bus(13): ミラーはヘッダ固定（Horizontal）`` () =
    let bus0, ppuBus = mkBus (mkCart Horizontal)
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy
