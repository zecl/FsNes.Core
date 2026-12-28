module FsNes.Core.Tests.Unit.Mapper.Mapper92Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// JALECO-JF-19（iNES mapper 92・燃えろ!! プロサッカー）。72 と同じ edge latch で、PRG が 4bit・$8000 が
// バンク 0 固定・$C000 が可変（72 と窓が逆）。音声チップは実装しない。
// 出典: NESdev INES_Mapper_092。

/// PRG 256KB（16KB x16・各先頭=バンク番号）+ CHR 128KB（8KB x16）。
let private mkCart () =
    { Header =
        { Mapper = 92
          PrgBanks = 16
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (16 * 0x4000) (fun i -> if i % 0x4000 = 0 then byte (i / 0x4000) else 0uy)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 0 }

let private create () = (Mapper.create (mkCart ())).Value

[<Fact>]
let ``mapper 92 は JalecoJf19 として生成される`` () =
    match create () with
    | JalecoJf19 _ -> ()
    | other -> failwithf "mapper 92 が JalecoJf19 に解決されない: %A" other

[<Fact>]
let ``bit7 の立ち上がりで $C000 の PRG を 4bit で選び、$8000 はバンク 0 に固定`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x8Duy // bit7=1, low=13
    Mapper.cpuRead st cart 0xC000us |> should equal 13uy
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy

[<Fact>]
let ``bit6 の立ち上がりで CHR 8KB を選ぶ`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x4Auy
    Mapper.chrBankOffsets st cart |> Array.head |> should equal (10 * 0x2000)

[<Fact>]
let ``bit7 が立ったままの書き込みではバンクが変わらない`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x83uy
    let st = Mapper.cpuWrite st cart 0x8000us 0x89uy
    Mapper.cpuRead st cart 0xC000us |> should equal 3uy

[<Fact>]
let ``save state を往復してもバンクと latch の状態が残る`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0xCEuy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
