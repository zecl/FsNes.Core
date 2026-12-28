module FsNes.Core.Tests.Unit.Emulator.JalecoSs88006SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

/// 全部の欄を初めの値から動かした Jaleco
let private mkNonTrivialJaleco () =
    let irq = JalecoSs88006Irq()
    irq.SetReloadNibble(0, 0xFuy)
    irq.SetReloadNibble(1, 0xEuy)
    irq.SetReloadNibble(2, 0xEuy)
    irq.SetReloadNibble(3, 0xBuy) // reload=0xBEEF
    irq.Reload() // counter=0xBEEF
    irq.SetControl 0x05uy // enable + 8bit mode
    irq.TickCpuCycle()

    let state =
        Jaleco(
            { Prg = [| 5; 6; 7 |]
              Chr = [| 10; 20; 30; 40; 50; 60; 70; 80 |]
              Mirror = Vertical },
            irq
        )

    state, irq

[<Fact>]
let ``Jaleco banking(PRG/CHR/Mirror)が save-state で round-trip する`` () =
    let state, _ = mkNonTrivialJaleco ()
    let dto = SaveState.mapperToDto state
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Jaleco(s, _) ->
        s.Prg |> should equal [| 5; 6; 7 |]
        s.Chr |> should equal [| 10; 20; 30; 40; 50; 60; 70; 80 |]
        s.Mirror |> should equal Vertical
    | other -> failwithf "expected Jaleco, got %A" other

[<Fact>]
let ``Jaleco cycle-IRQ 島（幅含む）が save-state で round-trip する`` () =
    let _, irq = mkNonTrivialJaleco ()
    let state = Jaleco(Mapper18.initial, irq)
    let dto = SaveState.mapperToDto state
    let restored = SaveState.mapperFromDto dto

    match restored with
    | Jaleco(_, rirq) -> rirq.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Jaleco, got %A" other
