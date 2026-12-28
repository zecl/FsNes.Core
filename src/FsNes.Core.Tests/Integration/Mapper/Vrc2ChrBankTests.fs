module FsNes.Core.Tests.Integration.Mapper.Vrc2ChrBankTests

open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// m22chrbankingtest。ROM は 8 フレームごとに $B001 = ii、$B003 = jj を書く（ii が 0〜15 を回るごとに jj を 1 足す）。
// VRC2a は下の 1 bit を使わないので、$0400 の 1 KB は (jj * 16 + ii) / 2 番になる。

[<Literal>]
let private Rom = "m22chrbankingtest/0-127.nes"

[<Literal>]
let private Banks = 128

/// 色の値を、出てきた順の番号に置き換える。強調で色が変わっても形は同じになる
let private shape (pixels: 'a[]) =
    let seen = System.Collections.Generic.Dictionary<'a, char>()

    pixels
    |> Array.map (fun p ->
        match seen.TryGetValue p with
        | true, c -> c
        | _ ->
            let c = char (int '0' + seen.Count)
            seen.[p] <- c
            c)
    |> System.String

/// タイル $40-$7F は、画面の列 14〜17・行 7〜22 に縦に並ぶ
let private pixelsOf (at: int -> int -> 'a) =
    [| for y in 0..127 do
           for x in 0..31 -> at x y |]

let private bankShape (chr: byte[]) (bank: int) =
    pixelsOf (fun x y ->
        let tile = (x / 8) * 16 + y / 8
        let row = bank * 0x400 + tile * 16 + (y &&& 7)
        let bit = 7 - (x &&& 7)
        ((int chr.[row] >>> bit) &&& 1) ||| (((int chr.[row + 8] >>> bit) &&& 1) <<< 1))
    |> shape

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``m22chrbankingtest: VRC2a の 128 バンクが順に 16 フレームずつ出る`` () =
    let path = TestRomPaths.romPath "m22chrbankingtest" "0-127.nes"
    let rom = File.ReadAllBytes path
    let chr = rom.[16 + int rom.[4] * 0x4000 ..]
    let shapes = Map.ofList [ for bank in 0 .. Banks - 1 -> bankShape chr bank, bank ]
    shapes.Count |> should equal Banks

    let emu =
        match NesEmulator.LoadRom path with
        | Ok emu -> emu :> IEmulator
        | Error e -> failwith $"読み込めない {e}"

    let bankNow () =
        emu.RunFrame()
        let frame = emu.FrameBuffer

        shapes
        |> Map.tryFind (pixelsOf (fun x y -> frame.[(56 + y) * 256 + 112 + x]) |> shape)
        |> Option.defaultValue -1

    // バンク 1 が出た最初のフレームから、1 周とその次のバンク 0 まで
    let mutable waited = 0

    while bankNow () <> 1 && waited < 120 do
        waited <- waited + 1

    let seen = 1 :: [ for _ in 2 .. (Banks + 1) * 16 -> bankNow () ]

    seen
    |> should
        equal
        [ for step in 0..Banks do
              for _ in 1..16 -> (step + 1) % Banks ]
