module FsNes.Core.Tests.Integration.Apu.ReadJoy3Tests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggConsoleRunner

// 出典: blargg read_joy3（christopherpow/nes-test-roms）。DMC の DMA が $4016 の読みを 1 つ余分に進める動きを見る。
// count_errors と count_errors_fast は回数を印字するだけで正解が書かれていないので、0 でないことと Failed が出ないことを見る。

let private path (name: string) = TestRomPaths.romPath "read_joy3" name

let private describe (name: string) (r: ConsoleRunResult) =
    $"{name}: passed={r.Passed} steps={r.Steps} timedOut={r.TimedOut}\n{r.Screen}"

[<RomFact("read_joy3/thorough_test.nes"); Trait("Category", "Rom")>]
let ``read_joy3 thorough_test が通過する`` () =
    let r = run (path "thorough_test.nes") 60_000_000
    Assert.True(r.Passed, describe "thorough_test" r)

let private loaded (name: string) =
    match NesMachine.loadRom (path name) with
    | Ok m -> m
    | Error e -> failwith $"{e}"

let private frames (machine: NesMachine) (n: int) =
    let target = NesMachine.frameCount machine + uint64 n

    while NesMachine.frameCount machine < target do
        match NesMachine.stepInPlace machine with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

// "Conflicts: 12/1000" の 12。1000 回を読み終えて印字されるまで待つ（最大 60 秒ぶん）
let private countAfter (label: string) (name: string) : int * string =
    let machine = loaded name

    let count () =
        let screen = TestMachine.decodeScreen machine

        let m = System.Text.RegularExpressions.Regex.Match(screen, label + @"\s*(\d+)/1000")

        (if m.Success then int m.Groups.[1].Value else -1), screen

    let mutable waited = 0

    while waited < 3600 && fst (count ()) < 0 do
        frames machine 60
        waited <- waited + 60

    count ()

[<RomFact("read_joy3/count_errors.nes"); Trait("Category", "Rom")>]
let ``read_joy3 count_errors は DMC とぶつかっても正しく読める`` () =
    let conflicts, screen = countAfter "Conflicts:" "count_errors.nes"
    Assert.True(conflicts > 0 && not (screen.Contains "Failed"), screen)

[<RomFact("read_joy3/count_errors_fast.nes"); Trait("Category", "Rom")>]
let ``read_joy3 count_errors_fast は 1 回読みだと DMC とぶつかって崩れる`` () =
    let errors, screen = countAfter "Errors:" "count_errors_fast.nes"
    Assert.True(errors > 0, screen)

[<RomFact("read_joy3/test_buttons.nes"); Trait("Category", "Rom")>]
let ``read_joy3 test_buttons は DMC を鳴らしながら 8 つのボタンを読み分ける`` () =
    let machine = loaded "test_buttons.nes"
    let frames = frames machine
    frames 60

    for bit in 0..7 do
        NesMachine.setInput machine 0 (1uy <<< bit)
        frames 12
        NesMachine.setInput machine 0 0uy
        frames 12

    frames 60
    let screen = TestMachine.decodeScreen machine
    Assert.True(screen.Contains "Passed", screen)
