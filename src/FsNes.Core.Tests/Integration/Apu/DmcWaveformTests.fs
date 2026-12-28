module FsNes.Core.Tests.Integration.Apu.DmcWaveformTests

open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// dmc_tests。合否を出さず、音の波の形で判定する。
// サンプルは 17 バイトの $55 なので、1 ビットごとに 2 上がって 2 下がる。$4011 への書き込みが波の目印になる。
// 回数と時刻は DMC の決まり（出典: https://www.nesdev.org/wiki/APU_DMC ）から手で出した。実機の録音とは比べていない。

/// 1 ビットの長さ（$4010 = 0）
[<Literal>]
let private Bit = 428

[<Literal>]
let private Byte = 3424

/// 1 命令ごとに見るので、時刻はこのくらいずれる
[<Literal>]
let private Slack = 12

/// 描画を切っているので、どのコマも同じ長さ
[<Literal>]
let private FrameDots = 89342

type private Change = { At: int; Level: int; Mark: bool }

let private changes (rom: string) : Change list =
    let mutable machine =
        match NesEmulator.LoadRomBytes(File.ReadAllBytes(TestRomPaths.rom rom)) with
        | Ok emu -> emu.Machine
        | Error e -> failwithf "%A" e

    NesMachine.setApuCatchUp false machine
    let pc () = (NesMachine.cpu machine).PC

    let level () =
        (NesMachine.apu machine).Dmc.OutputLevel

    let dot () =
        let ppu = NesMachine.ppu machine
        ppu.Scanline * 341 + ppu.Cycle

    let found = ResizeArray()
    // CPU の Cycles には DMA で止まった分が入らないので、PPU のドットで数える
    let mutable dots = 0
    let mutable last = level ()
    let mutable running = true

    while running do
        let at = pc ()
        let before = dot ()

        let mark =
            [ for i in 0us .. 2us -> NesMachine.peek machine (at + i) ] = [ 0x8Duy; 0x11uy; 0x40uy ]

        machine <- TestMachine.stepOnce machine
        running <- pc () <> at
        dots <- dots + (dot () - before + FrameDots) % FrameDots

        if level () <> last then
            last <- level ()

            found.Add
                { At = dots / 3
                  Level = last
                  Mark = mark }

    List.ofSeq found

/// low から始めて、上がる・下がるを n 回
let private swing (low: int) (n: int) =
    [ for i in 1..n -> if i % 2 = 1 then low + 2 else low ]

let private levels (xs: Change list) = xs |> List.map _.Level

/// 読み終わりの合図は、最後の 17 バイト目をバッファに取ったとき。15 バイト目の 8 ビット目と同じ時刻になる
let private endsWhenLastByteIsFetched (rom: string) =
    let xs = changes rom

    levels xs
    |> should equal ([ 0x20 ] @ swing 0x20 (15 * 8) @ [ 0 ] @ swing 0 16 @ [ 0x20 ])

    let drop = xs |> List.findIndex (fun x -> x.Mark && x.Level = 0)
    xs.[drop].At - xs.[drop - 1].At |> should be (lessThan 40)

    xs.[drop + 1].At - xs.[drop - 1].At
    |> should be (inRange (Bit - Slack) (Bit + Slack))

[<RomFact("dmc_tests/status.nes"); Trait("Category", "Rom")>]
let ``$4015 の bit4 は、鳴り終わったときでなく最後のバイトを読んだときに 0 になる`` () =
    endsWhenLastByteIsFetched "dmc_tests/status.nes"

[<RomFact("dmc_tests/status_irq.nes"); Trait("Category", "Rom")>]
let ``IRQ も、最後のバイトを読んだときに来る`` () =
    endsWhenLastByteIsFetched "dmc_tests/status_irq.nes"

[<RomFact("dmc_tests/buffer_retained.nes"); Trait("Category", "Rom")>]
let ``始めてすぐ止めても、バッファに取った 1 バイトは鳴る`` () =
    changes "dmc_tests/buffer_retained.nes"
    |> levels
    |> should equal (0x20 :: swing 0x20 8)

[<RomFact("dmc_tests/latency.nes"); Trait("Category", "Rom")>]
let ``鳴り始めは、止まらずに回っている 8 ビットの区切りにそろう`` () =
    let xs = changes "dmc_tests/latency.nes" |> List.tail
    let starts = xs |> List.filter (fun x -> x.Mark && x.Level = 0x24)
    starts |> should haveLength 4

    let parts =
        starts
        |> List.mapi (fun i start ->
            let next = if i = 3 then System.Int32.MaxValue else starts.[i + 1].At
            start, xs |> List.filter (fun x -> x.At > start.At && x.At < next))

    let first = (parts.[0] |> snd |> List.head).At

    for start, part in parts do
        let bits = part |> List.filter (fun x -> not x.Mark)
        let stop = (part |> List.find _.Mark).At
        let wait = bits.Head.At - start.At
        wait |> should be (inRange 0 (Byte + Slack))

        let phase = (bits.Head.At - first + Byte / 2) % Byte - Byte / 2
        abs phase |> should be (lessThan Slack)

        // 始めに 1 バイト、止めるまでに区切り（1 ビット目の 1 ビット前）が来るたびにもう 1 バイト読む。読んだ分は止めたあとも鳴る
        let fetched = 1 + (stop - start.At - wait + Bit) / Byte + 1
        bits |> should haveLength (8 * fetched)
