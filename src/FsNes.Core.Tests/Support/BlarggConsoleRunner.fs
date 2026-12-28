module FsNes.Core.Tests.Support.BlarggConsoleRunner

open FsNes.Core.Emulator

// 結果を画面にだけ出し、終わると無限ループに入る ROM を回す。タイル番号がそのまま ASCII なので、字として読める。

type ConsoleRunResult =
    { Passed: bool
      Screen: string
      Steps: int
      TimedOut: bool } // 終わる前に maxSteps へ到達

let dmcDmaRomPath (filename: string) = TestRomPaths.romPath "dmc_dma" filename

let mmc3IrqRomPath (filename: string) =
    TestRomPaths.romPath "mmc3_irq_tests" filename

let blarggPpu2005RomPath (filename: string) =
    TestRomPaths.romPath "blargg_ppu_tests_2005" filename

let cpuDummyReadsRomPath () =
    TestRomPaths.romPath "cpu_dummy_reads" "cpu_dummy_reads.nes"

let private decodeScreen (machine: NesMachine) : string = TestMachine.decodeScreen machine

/// 画面に "Passed"・"Failed"・"Error" のどれかが出るか、maxSteps まで回す。
let run (romPath: string) (maxSteps: int) : ConsoleRunResult =
    let mutable m =
        match NesMachine.loadRom romPath with
        | Ok machine -> machine
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let mutable steps = 0
    let mutable finished = false

    // dmc_dma は "Passed"、mmc3_irq_tests は "PASSED" と書く
    let containsCI (screen: string) (word: string) =
        screen.IndexOf(word, System.StringComparison.OrdinalIgnoreCase) >= 0

    let isDone (screen: string) =
        containsCI screen "Passed"
        || containsCI screen "Failed"
        || containsCI screen "Error"

    while steps < maxSteps && not finished do
        m <- TestMachine.stepOnce m
        steps <- steps + 1

        if steps % 16_000 = 0 then
            if isDone (decodeScreen m) then
                finished <- true

    let screen = decodeScreen m

    { Passed = containsCI screen "Passed"
      Screen = screen
      Steps = steps
      TimedOut = not finished }

/// 画面に結果の番号を出して PC が止まる ROM を回す。番号は呼ぶ側が Screen から読む。
/// NMI を待つ自己ループは 1 フレームで 1 万 step ほどなので、30000 step 変わらなければ止まったとみなす。
let runUntilHaltScreen (romPath: string) (maxSteps: int) : ConsoleRunResult =
    let mutable m =
        match NesMachine.loadRom romPath with
        | Ok machine -> machine
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let mutable steps = 0
    let mutable lastPc = 0xFFFFus
    let mutable samePc = 0

    while steps < maxSteps && samePc < 30_000 do
        m <- TestMachine.stepOnce m
        let pc = (NesMachine.cpu m).PC

        if pc = lastPc then
            samePc <- samePc + 1
        else
            samePc <- 0
            lastPc <- pc

        steps <- steps + 1

    let screen = decodeScreen m

    { Passed = false // 結果は Screen から読む
      Screen = screen
      Steps = steps
      TimedOut = samePc < 30_000 }
