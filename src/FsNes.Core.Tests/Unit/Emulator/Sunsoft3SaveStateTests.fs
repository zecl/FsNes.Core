module FsNes.Core.Tests.Unit.Emulator.Sunsoft3SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

// latch は、次の $C800 の書き込みが上位か下位か。落とすと、復元後の最初の書き込みが上下逆に入る

/// 全部の欄を初めの値から動かした Sunsoft-3
let private mkNonTrivialSunsoft3 () =
    let irq = Sunsoft3Irq()
    irq.WriteCounter 0xBEuy // 1 回目 = 上位
    irq.WriteCounter 0xEFuy // 2 回目 = 下位 → counter=0xBEEF
    irq.SetControl 0x10uy // enable
    irq.TickCpuCycle()
    irq.WriteCounter 0x12uy // latch を立てたまま（次は下位）

    let state =
        Sunsoft3(
            { Chr = [| 1uy; 2uy; 3uy; 4uy |]
              PrgBank = 0x05uy
              Mirror = 0x02uy },
            irq
        )

    state, irq

[<Fact>]
let ``Sunsoft-3 banking(CHR/PrgBank/Mirror)が save-state で round-trip する`` () =
    let state, _ = mkNonTrivialSunsoft3 ()
    let restored = SaveState.mapperFromDto (SaveState.mapperToDto state)

    match restored with
    | Sunsoft3(s, _) ->
        s.Chr |> should equal [| 1uy; 2uy; 3uy; 4uy |]
        s.PrgBank |> should equal 0x05uy
        s.Mirror |> should equal 0x02uy
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``Sunsoft-3 cycle-IRQ 島（counter/latch/enable/pending）が save-state で round-trip する`` () =
    let _, irq = mkNonTrivialSunsoft3 ()
    let state = Sunsoft3(Mapper67.initial, irq)
    let restored = SaveState.mapperFromDto (SaveState.mapperToDto state)

    match restored with
    | Sunsoft3(_, rirq) -> rirq.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``Sunsoft-3 Chr は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0uy; 1uy; 2uy; 3uy |]
    let state = Sunsoft3({ Mapper67.initial with Chr = chr }, Sunsoft3Irq())
    let dto = SaveState.mapperToDto state
    chr.[2] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Sunsoft3(s, _) -> s.Chr.[2] |> should equal 2uy
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``Sunsoft-3 復元後の島は元の島と独立（fresh 島に Restore）`` () =
    let state, irq = mkNonTrivialSunsoft3 ()
    let restored = SaveState.mapperFromDto (SaveState.mapperToDto state)
    irq.SetControl 0x00uy // 元の島を変える。latch と pending も消える

    match restored with
    | Sunsoft3(_, rirq) ->
        // 0xBEEF から 1 tick で 0xBEEE。$D800 が latch を戻しているので、次の 0x12 は上位に入って 0x12EE
        rirq.FullSnapshot().Counter |> should equal 0x12EE
        rirq.FullSnapshot().Enabled |> should equal true
    | other -> failwithf "expected Sunsoft3, got %A" other
