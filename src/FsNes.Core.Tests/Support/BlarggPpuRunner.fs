module FsNes.Core.Tests.Support.BlarggPpuRunner

open FsNes.Core.Emulator

type BlarggRunResult =
    { ExitCode: int // $6000 の値（0 = 通過）
      Message: string // $6004 からのヌル終端テキスト
      Steps: int
      TimedOut: bool }

let vblNmiTimingRomPath (filename: string) =
    TestRomPaths.romPath "vbl_nmi_timing" filename

let oamReadRomPath () =
    TestRomPaths.romPath "oam_read" "oam_read.nes"

let oamStressRomPath () =
    TestRomPaths.romPath "oam_stress" "oam_stress.nes"

let spriteHitRomPath (filename: string) =
    TestRomPaths.romPath "sprite_hit_tests" filename

let spriteOverflowRomPath (filename: string) =
    TestRomPaths.romPath "sprite_overflow_tests" filename

let mmc3TestRomPath (filename: string) =
    TestRomPaths.romPath "mmc3_test" filename

let mmc3Test2RomPath (filename: string) =
    TestRomPaths.romPath "mmc3_test_2" filename

let instrTestV5RomPath (filename: string) =
    TestRomPaths.romPath "instr_test_v5" filename

let cpuInterruptsRomPath (filename: string) =
    TestRomPaths.romPath "cpu_interrupts_v2" filename

let ppuVblNmiRomPath (filename: string) =
    TestRomPaths.romPath "ppu_vbl_nmi/rom_singles" filename

let instrTimingRomPath (filename: string) =
    TestRomPaths.romPath "instr_timing" filename

let instrMiscRomPath () =
    TestRomPaths.romPath "instr_misc" "instr_misc.nes"

let ppuReadBufferRomPath () =
    TestRomPaths.romPath "ppu_read_buffer" "test_ppu_read_buffer.nes"

let cpuResetRomPath (filename: string) =
    TestRomPaths.romPath "cpu_reset" filename

let branchTimingRomPath (filename: string) =
    TestRomPaths.romPath "branch_timing_tests" filename

let cpuTimingTest6RomPath () =
    TestRomPaths.romPath "cpu_timing_test6" "cpu_timing_test.nes"

let ppuOpenBusRomPath () =
    TestRomPaths.romPath "ppu_open_bus" "ppu_open_bus.nes"

let cpuExecSpaceApuRomPath () =
    TestRomPaths.romPath "cpu_exec_space" "test_cpu_exec_space_apu.nes"

let cpuExecSpacePpuioRomPath () =
    TestRomPaths.romPath "cpu_exec_space" "test_cpu_exec_space_ppuio.nes"

// $6000 は peek で覗く。read は PPU と APU を 1 CPU サイクル進めるので、毎ステップ読むと PPU が速く回ってしまう。
let private readMessage (machine: NesMachine) : string =
    let sb = System.Text.StringBuilder()
    let mutable addr = 0x6004us
    let mutable cont = true

    while cont do
        let b = NesMachine.peek machine addr

        if b = 0uy then
            cont <- false
        else
            sb.Append(char b) |> ignore
            addr <- addr + 1us

    sb.ToString()

// sprite_hit・sprite_overflow は $6000 を書かず 0 のままなので、終わったあとの画面に "PASSED" が在ることを求める。
/// PC の自己ループ（完了）へ落ちるまで回し、(machine, ステップ数, 自己ループを検出したか) を返す。
let runUntilHangMachine (romPath: string) (maxSteps: int) : NesMachine * int * bool =
    let mutable m =
        match NesMachine.loadRom romPath with
        | Ok machine -> machine
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let hangThreshold = 3000
    let mutable steps = 0
    let mutable lastPc = 0xFFFFus
    let mutable samePc = 0

    while steps < maxSteps && samePc < hangThreshold do
        m <- TestMachine.stepOnce m
        let pc = (NesMachine.cpu m).PC

        if pc = lastPc then
            samePc <- samePc + 1
        else
            samePc <- 0
            lastPc <- pc

        steps <- steps + 1

    (m, steps, samePc >= hangThreshold)

let runUntilHang (romPath: string) (maxSteps: int) : BlarggRunResult =
    let m, steps, hangDetected = runUntilHangMachine romPath maxSteps
    let screen = TestMachine.decodeScreen m

    let containsCI (word: string) =
        screen.IndexOf(word, System.StringComparison.OrdinalIgnoreCase) >= 0

    // PASSED も FAILED も無ければ、終わっていないので 0 以外にする
    let exitCode =
        if containsCI "FAILED" || containsCI "ERROR" then 1
        elif containsCI "PASSED" then 0
        else 2

    { ExitCode = exitCode
      Message = screen.TrimEnd()
      Steps = steps
      TimedOut = not hangDetected }

// $6000 = $81 は失敗でなく、100 ミリ秒以上待ってからリセットしてほしいという要求（blargg apu_reset の readme）。
// ROM の再ロードでは RAM が残らないので softReset で応える。
let runWithReset (romPath: string) (maxSteps: int) : BlarggRunResult =
    let mutable m =
        match NesMachine.loadRom romPath with
        | Ok machine -> machine
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let initLimit = 1_000_000
    // 100 ミリ秒は約 179k CPU サイクル
    let resetDelaySteps = 200_000
    // maxSteps はリセットのたびに数え直す。ここの上限は無限ループを防ぐため
    let maxResets = 8

    let mutable totalSteps = 0
    let mutable resets = 0
    let mutable finished = false
    let mutable timedOut = false

    let mutable init = 0

    while init < initLimit && NesMachine.peek m 0x6000us <> 0x80uy do
        m <- TestMachine.stepOnce m
        init <- init + 1

    totalSteps <- totalSteps + init

    if NesMachine.peek m 0x6000us <> 0x80uy then
        { ExitCode = -1
          Message = "ROM failed to initialize ($6000 never became $80)"
          Steps = totalSteps
          TimedOut = true }
    else
        while not finished && not timedOut do
            let mutable steps = 0

            while steps < maxSteps && NesMachine.peek m 0x6000us = 0x80uy do
                m <- TestMachine.stepOnce m
                steps <- steps + 1

            totalSteps <- totalSteps + steps

            if NesMachine.peek m 0x6000us = 0x80uy then
                timedOut <- true
            elif NesMachine.peek m 0x6000us = 0x81uy && resets < maxResets then
                for _ in 1..resetDelaySteps do
                    m <- TestMachine.stepOnce m

                totalSteps <- totalSteps + resetDelaySteps
                m <- NesMachine.softReset m
                resets <- resets + 1

                // $6000 は RAM なので、ROM が書き直すまで $81 のまま残る
                let mutable re = 0

                while re < initLimit && NesMachine.peek m 0x6000us <> 0x80uy do
                    m <- TestMachine.stepOnce m
                    re <- re + 1

                totalSteps <- totalSteps + re

                if NesMachine.peek m 0x6000us <> 0x80uy then
                    timedOut <- true
            else
                // 完了か、リセットの上限を超えた $81
                finished <- true

        { ExitCode = int (NesMachine.peek m 0x6000us)
          Message = readMessage m
          Steps = totalSteps
          TimedOut = timedOut }

/// $6000 が $80（実行中）になるのを待ち、$80 でなくなるまで回す。maxSteps は $80 のあいだの上限。
let run (romPath: string) (maxSteps: int) : BlarggRunResult =
    let mutable m =
        match NesMachine.loadRom romPath with
        | Ok machine -> machine
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let mutable steps = 0
    let initLimit = 1_000_000

    while steps < initLimit && NesMachine.peek m 0x6000us <> 0x80uy do
        m <- TestMachine.stepOnce m
        steps <- steps + 1

    if NesMachine.peek m 0x6000us <> 0x80uy then
        { ExitCode = -1
          Message = "ROM failed to initialize ($6000 never became $80)"
          Steps = steps
          TimedOut = true }
    else
        steps <- 0

        while steps < maxSteps && NesMachine.peek m 0x6000us = 0x80uy do
            m <- TestMachine.stepOnce m
            steps <- steps + 1

        let timedOut = steps >= maxSteps && NesMachine.peek m 0x6000us = 0x80uy

        { ExitCode = int (NesMachine.peek m 0x6000us)
          Message = readMessage m
          Steps = steps
          TimedOut = timedOut }
