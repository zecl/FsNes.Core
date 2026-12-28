module FsNes.Core.Tests.Unit.Mapper.Mapper94Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// HVC-UN1ROM（iNES mapper 94・戦場の狼）。UxROM と同じ窓で、$8000-$FFFF の bit2-4 が $8000 の 16KB を選ぶ。
// 出典: NESdev INES_Mapper_094。

/// PRG 128KB（16KB x8・各先頭=バンク番号）+ CHR-RAM。
let private mkCart () =
    { Header =
        { Mapper = 94
          PrgBanks = 8
          ChrBanks = 0
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> if i % 0x4000 = 0 then byte (i / 0x4000) else 0uy)
      ChrRom = Array.zeroCreate 0
      PrgRam = Array.zeroCreate 0 }

let private create () = (Mapper.create (mkCart ())).Value

[<Fact>]
let ``mapper 94 は Un1rom として生成される`` () =
    match create () with
    | Un1rom _ -> ()
    | other -> failwithf "mapper 94 が Un1rom に解決されない: %A" other

[<Fact>]
let ``bit2-4 が $8000 の 16KB を選び、$C000 は最終バンクに固定`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x0Cuy // bit2-4 = 3
    Mapper.cpuRead st cart 0x8000us |> should equal 3uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy

[<Fact>]
let ``bit0-1 と bit5-7 はバンクに効かない`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0xE3uy
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy

[<Fact>]
let ``save state を往復してもバンクが残る`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x14uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
