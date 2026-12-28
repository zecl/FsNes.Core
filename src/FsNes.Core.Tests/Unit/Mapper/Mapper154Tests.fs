module FsNes.Core.Tests.Unit.Mapper.Mapper154Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// NAMCOT-3453（iNES mapper 154・デビルマン）。88 と同じ banking に、$8000-$FFFF 全域の bit6 で
// 1 画面ミラー（0 = A / 1 = B）を選ぶビットが 1 本足されたもの。出典: NESdev INES_Mapper_154。

let private mkCart () =
    { Header =
        { Mapper = 154
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate (8 * 0x4000)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 0 }

let private create () = (Mapper.create (mkCart ())).Value

[<Fact>]
let ``mapper 154 は Namcot3453 として生成され、1 画面 A から始まる`` () =
    match create () with
    | Namcot3453(_, false) -> ()
    | other -> failwithf "mapper 154 が Namcot3453(_, false) に解決されない: %A" other

[<Fact>]
let ``$8000-$FFFF のどこに書いても bit6 で 1 画面 A / B が切り替わる`` () =
    let cart = mkCart ()

    let mirrorAfter addr value =
        Mapper.currentMirror (Mapper.cpuWrite (create ()) cart addr value) cart

    mirrorAfter 0x8000us 0x40uy |> should equal SingleScreenUpper
    mirrorAfter 0x8001us 0x40uy |> should equal SingleScreenUpper
    mirrorAfter 0xE000us 0x40uy |> should equal SingleScreenUpper
    mirrorAfter 0xE000us 0x00uy |> should equal SingleScreenLower
    Mapper.currentMirror (create ()) cart |> should equal SingleScreenLower

[<Fact>]
let ``banking は 88 と同じ`` () =
    let cart = mkCart ()

    let writes =
        [ 0x8000us, 0x00uy
          0x8001us, 0x44uy
          0x8000us, 0x02uy
          0x8001us, 0x05uy
          0x8000us, 0x06uy
          0x8001us, 0x03uy ]

    let s154 =
        writes |> List.fold (fun s (a, v) -> Mapper.cpuWrite s cart a v) (create ())

    let s88 =
        writes
        |> List.fold (fun s (a, v) -> Mapper.cpuWrite s cart a v) (Namco118 Mapper206.initial)

    Mapper.chrBankOffsets s154 cart |> should equal (Mapper.chrBankOffsets s88 cart)
    Mapper.prgBankOffsets s154 cart |> should equal (Mapper.prgBankOffsets s88 cart)

[<Fact>]
let ``ヘッダが 88 の デビルマン を 154 に補正する`` () =
    HeaderOverride.lookupMapper 0xD1691028u |> should equal (Some 154)

[<Fact>]
let ``save state を往復しても 1 画面 B の選択が残る`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x46uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
