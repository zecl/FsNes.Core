module FsNes.Core.Tests.Integration.Emulator.BattletoadsBootTests

open System.IO
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// 固まると、最後の 709 コマが同じ画面になる。正しければ 0 コマ。

[<Literal>]
let private Rom = "axrom/Battletoads (Japan).nes"

let private hash (fb: uint32[]) =
    let mutable h = 2166136261u

    for v in fb do
        h <- (h ^^^ v) * 16777619u

    h

[<RomFact(Rom, false, "FSNES_BATTLETOADS_ROM")>]
[<Trait("Category", "Rom")>]
let ``Battletoads はステージ 1 の頭で固まらない`` () =
    let rom = File.ReadAllBytes(RomPresence.resolve "FSNES_BATTLETOADS_ROM" Rom)

    match NesEmulator.LoadRomBytes rom with
    | Error e -> failwithf "load: %A" e
    | Ok emu ->
        let ie = emu :> IEmulator
        // Start でタイトルと作戦説明を送る。ステージが始まってから押すとポーズになるので、2250 で止める
        let presses = set [ 300; 600; 900; 1200; 1500; 1650; 1800; 1950; 2100; 2250 ]
        let mutable prev = 0u
        let mutable same = 0

        for f in 1..3000 do
            let pressing = presses |> Set.exists (fun p -> f >= p && f < p + 6)
            ie.SetInput(0, (if pressing then 0x08uy else 0uy))
            ie.RunFrame()
            let h = hash ie.FrameBuffer
            same <- (if h = prev then same + 1 else 0)
            prev <- h

        let pc = (NesMachine.cpu emu.Machine).PC
        Assert.True(same < 200, $"最後の {same} コマが同じ画面（PC=${pc:X4}）。$8609 の BIT $2002 ループなら、スプライト 0 ヒットを待って固まっている")
