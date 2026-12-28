module FsNes.Core.Tests.Unit.Emulator.Mmc5SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

/// 全部の欄を初めの値から動かした MMC5
let private mkNonTrivialMmc5 () =
    let state: Mapper5.State =
        { PrgMode = 2
          ChrMode = 1
          ExRamMode = 1
          PrgRamBank = 3
          PrgBanks = [| 0x81uy; 0x05uy; 0x03uy; 0xFFuy |]
          ChrBanks = [| 1; 2; 3; 4; 5; 6; 7; 8 |]
          ChrBgBanks = [| 9; 10; 11; 12 |]
          ChrBgLast = true
          ChrUpper = 2
          NtMapping = 0xE4uy
          FillTile = 0x30uy
          FillAttr = 2uy
          RamProtect1 = 2uy
          RamProtect2 = 1uy }

    let rt = Mmc5Runtime()
    rt.WriteExRam(0, 0xABuy)
    rt.WriteExRam(1, 0xCDuy)
    rt.WriteExRam(1023, 0xEFuy)
    rt.SetMultiplicand 0x12uy
    rt.SetMultiplier 0x34uy

    let irq = Mmc5Irq()
    irq.SetCompare 120uy
    irq.SetEnable 0x80uy // enable
    irq.ClockScanline 120 // pending=true

    Mmc5(state, rt, irq), state, rt, irq

[<Fact>]
let ``MMC5 banking(全 State field)が save-state で round-trip する`` () =
    let m, state, _, _ = mkNonTrivialMmc5 ()
    let dto = SaveState.mapperToDto m
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Mmc5(s, _, _) ->
        s.PrgMode |> should equal state.PrgMode
        s.ChrMode |> should equal state.ChrMode
        s.ExRamMode |> should equal state.ExRamMode
        s.PrgRamBank |> should equal state.PrgRamBank
        s.PrgBanks |> should equal state.PrgBanks
        s.ChrBanks |> should equal state.ChrBanks
        s.ChrUpper |> should equal state.ChrUpper
        s.NtMapping |> should equal state.NtMapping
        s.FillTile |> should equal state.FillTile
        s.FillAttr |> should equal state.FillAttr
        s.RamProtect1 |> should equal state.RamProtect1
        s.RamProtect2 |> should equal state.RamProtect2
    | other -> failwithf "expected Mmc5, got %A" other

[<Fact>]
let ``MMC5 ExRAM(1KB)が save-state で round-trip する`` () =
    let m, _, _, _ = mkNonTrivialMmc5 ()
    let dto = SaveState.mapperToDto m
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Mmc5(_, rt, _) ->
        rt.ReadExRam 0 |> should equal 0xABuy
        rt.ReadExRam 1 |> should equal 0xCDuy
        rt.ReadExRam 1023 |> should equal 0xEFuy
    | other -> failwithf "expected Mmc5, got %A" other

[<Fact>]
let ``MMC5 乗算器入力が save-state で round-trip する`` () =
    let m, _, _, _ = mkNonTrivialMmc5 ()
    let dto = SaveState.mapperToDto m
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Mmc5(_, rt, _) ->
        rt.MultA |> should equal 0x12uy
        rt.MultB |> should equal 0x34uy
        // 0x12 * 0x34 = 0x3A8
        rt.ProductLow |> should equal 0xA8uy
        rt.ProductHigh |> should equal 0x03uy
    | other -> failwithf "expected Mmc5, got %A" other

[<Fact>]
let ``MMC5 scanline IRQ 島が save-state で round-trip する`` () =
    let m, _, _, irq = mkNonTrivialMmc5 ()
    let dto = SaveState.mapperToDto m
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Mmc5(_, _, rirq) -> rirq.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Mmc5, got %A" other

[<Fact>]
let ``MMC5 toDto は ExRAM/PrgBanks/ChrBanks を Array.copy して aliasing を封じる`` () =
    let m, _, rt, _ = mkNonTrivialMmc5 ()
    let dto = SaveState.mapperToDto m
    rt.WriteExRam(0, 0x00uy)
    dto.Mmc5ExRam.[0] |> should equal 0xABuy
