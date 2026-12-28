module FsNes.Core.Tests.Support.VblNmiTimingRunner

open FsNes.Core.Cpu
open FsNes.Core.Emulator

type VblNmiResult =
    { F8: byte // ZP $F8 の最終値（$01 = 通過、$02 以上 = 失敗の番号）
      PC: uint16
      Steps: int
      TimedOut: bool
      HangDetected: bool }

[<Literal>]
let private HangWindow = 1000

let vblNmiTimingRomPath (filename: string) =
    TestRomPaths.romPath "vbl_nmi_timing" filename

let run (romPath: string) (maxSteps: int) : VblNmiResult =
    let machine =
        match NesMachine.loadRom romPath with
        | Ok m -> m
        | Error e -> failwith $"iNES 読み込み失敗: {e}"

    let mutable m = machine
    let mutable steps = 0
    let recentPcs = Array.create HangWindow 0us
    let mutable hangDetected = false

    while steps < maxSteps && not hangDetected do
        match NesMachine.step m with
        | Ok m' -> m <- m'
        | Error _ -> ()

        recentPcs[steps % HangWindow] <- NesMachine.cpu m |> fun s -> s.PC
        steps <- steps + 1

        if steps >= HangWindow then
            let firstPc = recentPcs[0]
            hangDetected <- Array.forall (fun pc -> pc = firstPc) recentPcs

    { // read だと PPU が 1 CPU サイクル進むので、peek で覗く
      F8 = NesMachine.peek m 0x00F8us
      PC = (NesMachine.cpu m).PC
      Steps = steps
      TimedOut = steps >= maxSteps && not hangDetected
      HangDetected = hangDetected }
