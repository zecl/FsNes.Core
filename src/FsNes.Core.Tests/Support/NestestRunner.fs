module FsNes.Core.Tests.Support.NestestRunner

open FsNes.Core.Cpu
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.NestestLog

type NestestRunResult =
    { Snapshots: CpuSnapshot list
      Steps: int
      FinalState: CpuState
      Error: CpuError option }

module NestestRunner =

    let nestestRomPath () = TestRomPaths.rom "nestest.nes"

    let nestestLogPath () = TestRomPaths.rom "nestest.log"

    let runWithMachine (machine: NesMachine) (maxSteps: int) : NestestRunResult =
        let mutable m = machine
        let snapshots = ResizeArray<CpuSnapshot>(maxSteps)
        let mutable steps = 0
        let mutable error = None

        while steps < maxSteps && error.IsNone do
            snapshots.Add(CpuSnapshot.fromState (NesMachine.cpu m))

            match NesMachine.step m with
            | Ok m' ->
                m <- m'
                steps <- steps + 1
            | Error e -> error <- Some e

        { Snapshots = snapshots |> Seq.toList
          Steps = steps
          FinalState = NesMachine.cpu m
          Error = error }

    let run (maxSteps: int) : NestestRunResult =
        let path = nestestRomPath ()

        if not (System.IO.File.Exists path) then
            failwith $"nestest.nes が見つかりません: {path}"

        match NesMachine.loadRom path with
        | Error e -> failwith $"iNES 読み込み失敗: {e}"
        | Ok machine ->
            let m = NesMachine.enterNestestAutoMode machine
            runWithMachine m maxSteps

    /// 各命令の実行前の状態を、nestest.log と同じ形の行にして返す。PPU の位置は実際の PPU から取る。
    let runTraceLines (maxSteps: int) : string list =
        let path = nestestRomPath ()

        if not (System.IO.File.Exists path) then
            failwith $"nestest.nes が見つかりません: {path}"

        match NesMachine.loadRom path with
        | Error e -> failwith $"iNES 読み込み失敗: {e}"
        | Ok machine ->
            let mutable m = NesMachine.enterNestestAutoMode machine
            let lines = ResizeArray<string>(maxSteps)
            let mutable steps = 0
            let mutable stop = false

            while steps < maxSteps && not stop do
                let cpu = NesMachine.cpu m
                let ppu = NesMachine.ppu m

                let pos: PpuPos =
                    { Scanline = ppu.Scanline
                      Dot = ppu.Cycle }

                lines.Add(CpuTrace.formatLine cpu (NesMachine.peek m) pos)

                match NesMachine.step m with
                | Ok m' ->
                    m <- m'
                    steps <- steps + 1
                | Error _ -> stop <- true

            lines |> Seq.toList

    let loadExpectedSnapshots () =
        let path = nestestLogPath ()

        if not (System.IO.File.Exists path) then
            failwith $"nestest.log が見つかりません: {path}"

        let lines = System.IO.File.ReadAllLines path
        let parsed = NestestLogLoader.loadSnapshots lines

        if not parsed.SkippedLines.IsEmpty then
            let first = parsed.SkippedLines.[0]

            failwith $"nestest.log のパースに失敗: line {fst first}: {snd first}"

        parsed.Snapshots
