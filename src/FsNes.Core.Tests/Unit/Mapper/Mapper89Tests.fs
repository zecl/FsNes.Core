module FsNes.Core.Tests.Unit.Mapper.Mapper89Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// SUNSOFT-2 の 89 版（天下のご意見番 水戸黄門）。$8000-$FFFF [CPPP MCCC]。出典: NESdev INES_Mapper_089。

/// PRG 128KB（16KB x8・各先頭=バンク番号）+ CHR 128KB（8KB x16）。
let private mkCart () =
    { Header =
        { Mapper = 89
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> if i % 0x4000 = 0 then byte (i / 0x4000) else 0uy)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 0 }

let private create () = (Mapper.create (mkCart ())).Value

[<Fact>]
let ``mapper 89 は Sunsoft89 として生成される`` () =
    match create () with
    | Sunsoft89 _ -> ()
    | other -> failwithf "mapper 89 が Sunsoft89 に解決されない: %A" other

[<Fact>]
let ``bit4-6 が $8000 の PRG 16KB、$C000 は最終バンクに固定`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x50uy
    Mapper.cpuRead st cart 0x8000us |> should equal 5uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy

[<Fact>]
let ``CHR は bit7 と bit0-2 の 4 ビット`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x85uy // bit7=1, bit0-2=5 → 13
    Mapper.chrBankOffsets st cart |> Array.head |> should equal (13 * 0x2000)

[<Fact>]
let ``bit3 で 1 画面ミラーの A / B を選ぶ`` () =
    let cart = mkCart ()

    Mapper.currentMirror (Mapper.cpuWrite (create ()) cart 0x8000us 0x08uy) cart
    |> should equal SingleScreenUpper

    Mapper.currentMirror (Mapper.cpuWrite (create ()) cart 0x8000us 0xF7uy) cart
    |> should equal SingleScreenLower

[<Fact>]
let ``save state を往復してもバンクとミラーが残る`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0xBDuy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
