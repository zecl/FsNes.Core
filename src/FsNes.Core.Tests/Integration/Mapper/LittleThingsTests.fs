module FsNes.Core.Tests.Integration.Mapper.LittleThingsTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Tests.Support

// little-things-nes 20.10 のマッパーの試験。期待する行は配布元の README とソースから取る。
// fme7acktest の $0E・$0F の行だけは、nesdev wiki で取り下げの働きが $0D にしか無いことから決めた。

[<Literal>]
let private Suite = "little_things"

[<Literal>]
let private First = "little_things/bntest-h.nes"

let private load (rom: string) =
    match NesEmulator.LoadRom(TestRomPaths.romPath Suite rom) with
    | Ok emu -> emu
    | Error e -> failwith $"{rom}: 読み込めない {e}"

let private run (frames: int) (emu: NesEmulator) =
    for _ in 1..frames do
        (emu :> IEmulator).RunFrame()

let private line (letter: byte -> char) (emu: NesEmulator) (row: int) =
    let bus = NesMachine.ppuBus emu.Machine

    System.String [| for col in 0..31 -> letter (bus.Read(0x2000us + uint16 (row * 32 + col))) |]
    |> fun s -> s.Trim()

/// 8x16 の字。上の段のタイル番号を 2 で割ると ASCII になる
let private tall (tile: byte) =
    if tile < 0x40uy then ' ' else char (tile / 2uy)

/// test28 の最後のバンク以外の字。ASCII の下 6 ビット
let private low6 (tile: byte) =
    if tile < 0x20uy then char (tile + 0x40uy) else char tile

/// want の行が全部そろうまで、limit フレームを上限に回す
let private waitFor (rom: string) (limit: int) letter (want: (int * string) list) (emu: NesEmulator) =
    let shown () =
        want |> List.map (fun (row, _) -> row, line letter emu row)

    let mutable frame = 0

    while frame < limit && shown () <> want do
        run 1 emu
        frame <- frame + 1

    (rom, shown ()) |> should equal (rom, want)

[<RomFact(First); Trait("Category", "Rom")>]
let ``BNTest: 512 KB の全部のバンクが見え、ネームテーブルの並びが基板どおり`` () =
    for rom, nametables in
        [ "bntest-h.nes", "00220022"
          "bntest-v.nes", "01010101"
          "bntest-aorom.nes", "00004444" ] do
        load rom |> waitFor rom 300 tall [ 12, "0123456789ABCDEF"; 19, nametables ]

[<RomFact(First); Trait("Category", "Rom")>]
let ``fme7acktest: IRQ は $0D への書き込みで取り下げ、$0E・$0F では取り下げない`` () =
    load "fme7acktest.nes"
    |> waitFor
        "fme7acktest.nes"
        300
        tall
        [ 13, "Write $0D=$00   Acked"
          15, "Write $0D=$01   Acked"
          17, "Write $0D=$80   Acked"
          19, "Write $0D=$81   Acked"
          21, "Write $0E=$FF   No ack"
          23, "Write $0F=$FF   No ack" ]

[<RomFact(First); Trait("Category", "Rom")>]
let ``fme7ramtest: WRAM 8 KB は、どのバンクを選んでも同じ所が見える`` () =
    load "fme7ramtest.nes"
    |> waitFor "fme7ramtest.nes" 300 tall [ 11, "C0: C0 C0 C0 C0 C0 C0 C0 C0"; 13, "C8: C0 C0 C0 C0 C0 C0 C0 C0" ]

/// 行 18 の列 11 から、2 タイル 1 組の画が 8 つ並ぶ
let private mirrorDigits (emu: NesEmulator) =
    let bus = NesMachine.ppuBus emu.Machine

    System.String
        [| for i in 0..7 ->
               match bus.Read(0x2000us + uint16 (18 * 32 + 10 + i * 2)) with
               | 0xC8uy -> '0'
               | 0xCCuy -> '1'
               | _ -> '?' |]

[<RomFact(First); Trait("Category", "Rom")>]
let ``test78: ミラーの切り替えが submapper どおり`` () =
    let want =
        [ "test78-0h.nes", "00110011"
          "test78-0v.nes", "01010101"
          "test78-submapper1.nes", "00001111"
          "test78-submapper3.nes", "00110101" ]

    [ for rom, _ in want do
          let emu = load rom
          run 300 emu
          rom, mirrorDigits emu ]
    |> should equal want

[<RomFact(First); Trait("Category", "Rom")>]
let ``test28: 自動試験を通り、リセットしてもバンクが変わらない`` () =
    for rom, limit in [ "test28.nes", 2000; "test28-8Mbit.nes", 3500 ] do
        let emu = load rom
        run 120 emu
        (emu :> IEmulator).SetInput(0, 1uy <<< NesButton.bit Start)
        run 4 emu
        (emu :> IEmulator).SetInput(0, 0uy)
        waitFor rom limit tall [ 8, "One last thing:"; 10, "Please press the Reset" ] emu

        (emu :> ISoftReset).SoftReset()
        waitFor rom 300 low6 [ 8, "PASS!"; 9, "RESET LEAVES BANK UNCHANGED." ] emu
