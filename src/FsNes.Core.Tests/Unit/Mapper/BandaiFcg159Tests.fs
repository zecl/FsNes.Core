module FsNes.Core.Tests.Unit.Mapper.BandaiFcg159Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Ppu

// Bandai mapper 159（まじかるタルるートくん 1 / 2）。LZ93D50 + 128byte serial EEPROM(24C01)。
// レジスタ帯・IRQ・$6000-$7FFF read の bit4 は sub5 と同じで、違うのは EEPROM のチップだけ。

/// PRG 128KB + CHR 128KB（タルるートくんの実サイズ）。
let private mkCart () =
    { Header =
        { Mapper = 159
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate (8 * 0x4000)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 8192 }

/// $800D に SCL/SDA を書いて、$6000 の bit4 から SDA を読む（ゲームと同じ経路）。
let private bus (st: MapperState) =
    let write scl sda =
        Mapper.applyBandaiEepromWrite st 0x800Dus (byte ((scl <<< 5) ||| (sda <<< 6)))

    let read () =
        match Mapper.expansionRead st 0x6000us with
        | ValueSome v -> (int v >>> 4) &&& 1
        | ValueNone -> failwith "$6000 の read が EEPROM に届いていない"

    write, read

[<Fact>]
let ``mapper 159 は Bandai(Lz93d50C01) と 24C01 で生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(Bandai(s, _, eeprom)) ->
        s.Variant |> should equal BandaiFcg.Lz93d50C01
        eeprom.Chip |> should equal X24C01
    | other -> failwithf "mapper 159 が Bandai に解決されない: %A" other

[<Fact>]
let ``$800D と $6000 を通して、タルるートくんの最初の命令に ACK が返る`` () =
    let st = (Mapper.create (mkCart ())).Value
    let write, read = bus st
    write 1 1
    write 1 0 // START

    for b in [ 0; 0; 0; 0; 0; 0; 0; 1 ] do
        write 0 b
        write 1 b

    write 0 0
    write 1 0
    read () |> should equal 0

[<Fact>]
let ``159 のレジスタ帯は $8000-$FFFF（$6000 帯の書き込みは banking を変えない）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let viaHigh = Mapper.cpuWrite st cart 0x8008us 3uy
    let viaLow = Mapper.cpuWrite (Mapper.create cart).Value cart 0x6008us 3uy

    match viaHigh, viaLow with
    | Bandai(hi, _, _), Bandai(lo, _, _) ->
        hi.Prg16 |> should equal 3
        lo.Prg16 |> should equal 0
    | other -> failwithf "Bandai でなくなった: %A" other

[<Fact>]
let ``バッテリーの中身は EEPROM の 128 バイト`` () =
    let m = NesMachine.fromCartridge (mkCart ()) (Mapper.create (mkCart ())).Value

    match NesMachine.trySaveBattery m with
    | Some bytes -> bytes.Length |> should equal 128
    | None -> failwith "バッテリーが出てこない"
