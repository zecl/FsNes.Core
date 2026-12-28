module FsNes.Core.Tests.Integration.Input.PaddleTest3Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Tests.Support

// PaddleTest3。NES の 1P 側のパドルを読み、ネームテーブルの 11 行目に「Value: 4D」の形で出す。
// 文字のタイルは ASCII で、16 進の数字だけ $10 + 値。合否の線は README と同じで、つまみの端から端で 4D〜ED。

[<Literal>]
let private Rom = "PaddleTest3/PaddleTest.nes"

let private shown (position: int) : string =
    match NesEmulator.LoadRom(TestRomPaths.rom Rom) with
    | Error e -> failwith $"{e}"
    | Ok emu ->
        let input = emu :> IExpansionInput
        input.PaddleAttached <- Some NesPort1
        input.SetPaddle(position, false)

        for _ in 1..120 do
            (emu :> IEmulator).RunFrame()

        let bus = NesMachine.ppuBus emu.Machine

        [ for column in 11..19 -> bus.Peek(uint16 (0x2000 + 11 * 32 + column)) ]
        |> List.map (fun tile ->
            if tile < 0x20uy then
                "0123456789ABCDEF".[int tile - 0x10]
            else
                char tile)
        |> System.String.Concat

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``PaddleTest3 は、つまみの位置に合わせて 4D から ED までの値を出す`` () =
    [ 0; 51; 102; 153; 204; 255 ]
    |> List.map shown
    |> should equal [ "Value: 4D"; "Value: 6D"; "Value: 8D"; "Value: AD"; "Value: CD"; "Value: ED" ]
