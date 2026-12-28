module FsNes.Core.Tests.Unit.Emulator.BandaiSaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

/// 全部の欄を初めの値から動かした Bandai
let private mkNonTrivialBandai () =
    let irq = BandaiFcgIrq()
    irq.SetLatchLo 0x34uy
    irq.SetLatchHi 0x12uy
    irq.SetControl 0x01uy // enable + counter=reload=0x1234
    irq.TickCpuCycle() // counter=0x1233

    let ee = SerialEeprom(C24C02)
    // I2C は START のあと、制御バイトの途中で止める
    ee.Write(1, 1)
    ee.Write(1, 0) // START
    ee.Write(0, 1)
    ee.Write(1, 1) // 1bit clock in

    let state =
        Bandai(
            { Prg16 = 5
              Chr = [| 10; 20; 30; 40; 50; 60; 70; 80 |]
              Mirror = SingleScreenLower
              Variant = BandaiFcg.Lz93d50
              PrgRam = false },
            irq,
            ee
        )

    state, irq, ee

[<Fact>]
let ``Bandai banking(PRG/CHR/Mirror)が save-state で round-trip する`` () =
    let state, _, _ = mkNonTrivialBandai ()
    let dto = SaveState.mapperToDto state
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Bandai(s, _, _) ->
        s.Prg16 |> should equal 5
        s.Chr |> should equal [| 10; 20; 30; 40; 50; 60; 70; 80 |]
        s.Mirror |> should equal SingleScreenLower
    | other -> failwithf "expected Bandai, got %A" other

[<Fact>]
let ``Bandai cycle-IRQ 島が save-state で round-trip する`` () =
    let _, irq, _ = mkNonTrivialBandai ()
    let state = Bandai(BandaiFcg.initial, irq, SerialEeprom(C24C02))
    let dto = SaveState.mapperToDto state
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Bandai(_, rirq, _) -> rirq.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Bandai, got %A" other

[<Fact>]
let ``Bandai EEPROM 島が save-state で round-trip する`` () =
    let _, _, ee = mkNonTrivialBandai ()
    let state = Bandai(BandaiFcg.initial, BandaiFcgIrq(), ee)
    let dto = SaveState.mapperToDto state
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Bandai(_, _, ree) -> ree.FullSnapshot() |> should equal (ee.FullSnapshot())
    | other -> failwithf "expected Bandai, got %A" other

[<Fact>]
let ``FCG-2(sub4) variant + direct-counter IRQ が save-state で round-trip する`` () =
    // sub4 は $x00A で reload を写さないので、counter は 0x00AA のまま
    let irq = BandaiFcgIrq(true) // direct-counter
    irq.SetLatchLo 0xAAuy // direct: counter lo=0xAA
    irq.SetLatchHi 0x00uy // counter=0x00AA
    irq.SetControl 0x01uy // enable（direct ゆえ counter 不変=0x00AA）

    let state =
        Bandai(
            { Prg16 = 3
              Chr = Array.init 8 (fun i -> i + 1)
              Mirror = Horizontal
              Variant = BandaiFcg.Fcg12
              PrgRam = false },
            irq,
            SerialEeprom(C24C02)
        )

    let restored = SaveState.mapperFromDto (SaveState.mapperToDto state)

    match restored with
    | Bandai(s, rirq, _) ->
        s.Variant |> should equal BandaiFcg.Fcg12
        s.Prg16 |> should equal 3
        rirq.FullSnapshot().Counter |> should equal 0x00AA
        rirq.SetLatchLo 0x55uy // direct: counter lo 直書き → counter=0x0055
        rirq.SetControl 0x01uy // direct: reload copy しない → counter 不変
        rirq.FullSnapshot().Counter |> should equal 0x0055
    | other -> failwithf "expected Bandai, got %A" other

[<Fact>]
let ``mapper153 の Variant と PrgRam が save-state で round-trip する`` () =
    // Variant を落とすと sub5 として動き、PRG の後半 256KB に届かない
    let state =
        Bandai(
            { BandaiFcg.initial153 with
                Prg16 = 7
                Chr = Array.init 8 (fun i -> i % 2) // outer=1 相当の bit0 パターン
                PrgRam = true },
            BandaiFcgIrq(),
            SerialEeprom(C24C02)
        )

    match SaveState.mapperFromDto (SaveState.mapperToDto state) with
    | Bandai(s, _, _) ->
        s.Variant |> should equal BandaiFcg.Lz93d50Sram
        s.PrgRam |> should equal true
        s.Prg16 |> should equal 7
        s.Chr |> should equal (Array.init 8 (fun i -> i % 2))
    | other -> failwithf "expected Bandai(153), got %A" other

[<Fact>]
let ``mapper153 の PrgRam=false も round-trip する（既定値に化けない）`` () =
    let state =
        Bandai(
            { BandaiFcg.initial153 with
                PrgRam = false },
            BandaiFcgIrq(),
            SerialEeprom(C24C02)
        )

    match SaveState.mapperFromDto (SaveState.mapperToDto state) with
    | Bandai(s, _, _) ->
        s.Variant |> should equal BandaiFcg.Lz93d50Sram
        s.PrgRam |> should equal false
    | other -> failwithf "expected Bandai(153), got %A" other
