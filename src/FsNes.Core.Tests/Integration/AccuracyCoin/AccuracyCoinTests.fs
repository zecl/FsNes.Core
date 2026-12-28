module FsNes.Core.Tests.Integration.AccuracyCoin.AccuracyCoinTests

open System
open System.IO
open System.Text
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// 出典: https://github.com/100thCoin/AccuracyCoin の 49387b0（MIT License）。
// 項目の名前と結果の番地は、ROM の中のメニューの表（AccuracyCoin.asm の TableTable）から読む。

[<Literal>]
let private Rom = "accuracycoin/AccuracyCoin.nes"

[<Literal>]
let private TableTable = 0x8100

[<Literal>]
let private Pages = 22

/// 全部を回しているあいだ 0 でない（AccuracyCoin.asm の RunningAllTests）
[<Literal>]
let private RunningAllTests = 0x35us

/// 合否の無い項目（DRAW）の結果の番地（AccuracyCoin.asm の result_DrawTest）
[<Literal>]
let private DrawResult = 0x03FF

[<Literal>]
let private StartButton = 0x08uy

[<Literal>]
let private MaxFrames = 8000

type private Item = { Name: string; Result: int }

let private draws =
    [ "Power On State / PPU Reset Flag"
      "Power On State / CPU RAM"
      "Power On State / CPU Registers"
      "Power On State / PPU RAM"
      "Power On State / Palette RAM" ]

/// 作者がメニューから外していて、動かす口の無い項目
let private unlisted =
    [ "RMW $2007 Extra Write", 0x464; "Palette Corruption", 0x400 ]

let private menu (rom: byte[]) : Item list =
    let at (addr: int) = int rom.[addr - 0x8000 + 16]
    let word addr = at addr ||| (at (addr + 1) <<< 8)

    let rec text (sb: StringBuilder) addr =
        match at addr with
        | 0xFF -> sb.ToString(), addr + 1
        | c ->
            let s =
                match c with
                | 0xF0 -> " Indirect"
                | 0xF1 -> " ZeroPage"
                | 0xF2 -> " Absolute"
                | 0xF3 -> " Immediate"
                | 0xF4 -> "Unofficial Instructions: "
                | _ -> string (char c)

            text (sb.Append s) (addr + 1)

    let rec items title addr =
        if at addr = 0xFF then
            []
        else
            let name, next = text (StringBuilder()) addr

            { Name = $"{title} / {name}"
              Result = word next }
            :: items title (next + 4)

    [ 0 .. Pages - 1 ]
    |> List.collect (fun page ->
        let title, first = text (StringBuilder()) (word (TableTable + page * 2))
        items title first)

let private isDraw (item: Item) = item.Result = DrawResult

let private load () = File.ReadAllBytes(TestRomPaths.rom Rom)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``AccuracyCoin のメニューは、合否の出る 147 項目と、合否の無い 5 項目`` () =
    let drawn, judged = menu (load ()) |> List.partition isDraw
    Assert.Equal<string list>(draws, drawn |> List.map _.Name)
    Assert.Equal(147, judged |> List.distinctBy _.Result |> List.length)
    Assert.Equal(147, judged.Length)

    for name, result in unlisted do
        Assert.DoesNotContain(judged, fun item -> item.Result = result || item.Name.EndsWith name)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``AccuracyCoin の合否の出る項目が、全部通過する`` () =
    let rom = load ()

    let emu =
        match NesEmulator.LoadRomBytes rom with
        | Ok e -> e
        | Error e -> failwith $"ROM を読めない: {e}"

    let machine = emu :> IEmulator
    let peek addr = NesMachine.peek emu.Machine addr

    let run frames =
        for _ in 1..frames do
            machine.RunFrame()
            machine.DrainAudio() |> ignore

    run 120
    machine.SetInput(0, StartButton)
    run 5
    machine.SetInput(0, 0uy)
    Assert.True(peek RunningAllTests <> 0uy, "Start を押しても、全部の項目が始まらない")

    let mutable frames = 0
    let mutable quiet = 0

    let mutable crash = ""

    while quiet < 300 && frames < MaxFrames && crash = "" do
        try
            run 1
        with e ->
            crash <- $"、途中で止まった: {e.Message}"

        frames <- frames + 1
        quiet <- if peek RunningAllTests = 0uy then quiet + 1 else 0

    // 下の 2 bit が 1 なら通過、2 なら失敗で、上の 6 bit は通り方か失敗の番号。
    let problem (item: Item) =
        match int (peek (uint16 item.Result)) with
        | v when v &&& 3 = 1 -> None
        | 0 -> Some $"{item.Name}: 動いていない"
        | v when v &&& 3 = 2 -> Some $"{item.Name}: 失敗 {v >>> 2}"
        | v -> Some $"{item.Name}: 結果が 0x{v:X2}"

    let problems =
        menu rom |> List.filter (fun item -> not (isDraw item)) |> List.choose problem

    Assert.True(
        List.isEmpty problems && quiet >= 300 && crash = "",
        $"通過しなかった項目 {problems.Length}、最後まで走った={quiet >= 300}（{frames} コマ{crash}）\n{String.Join('\n', problems)}"
    )
