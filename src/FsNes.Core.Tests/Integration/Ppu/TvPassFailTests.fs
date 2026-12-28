module FsNes.Core.Tests.Integration.Ppu.TvPassFailTests

open System.Security.Cryptography
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// tvpassfail の合否は NTSC の表示で決まるので、ここでは合格した Core の出力（色の番号と強調ビット）をハッシュで固定する。
// 60 コマ待ち、A を 3 コマ押して 10 コマ離すのを 1 回で 1 画面目、2 回で 2 画面目。

[<Literal>]
let private Rom = "tvpassfail/tv.nes"

// 64 色を緑と青の濃さで分ける。強調で暗くしても、$xE・$xF のほかは 512 通りが重ならない（灰色の濃さで分けると 438 通りに重なる）
let private codes: uint32[] =
    Array.init 64 (fun i -> 0xFFFF0000u ||| (uint32 (255 - i) <<< 8) ||| uint32 (255 - 2 * i))

// 出力の色を (強調 <<< 6) ||| 色の番号 に戻す。$xE・$xF は強調で色が変わらないので、強調 0 に寄せる
let private lookup =
    let table = System.Collections.Generic.Dictionary<uint32, uint16>()

    Palette.tinted false codes
    |> Array.iteri (fun i c -> table.TryAdd(c, uint16 i) |> ignore)

    table

let private entries (frame: uint32[]) : byte[] =
    frame
    |> Array.collect (fun c ->
        match lookup.TryGetValue c with
        | true, e -> [| byte e; byte (e >>> 8) |]
        | _ -> failwith $"パレットに無い色: %08X{c}")

let private hex (bytes: byte[]) =
    System.Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant()

let private start (presses: int) : IEmulator =
    match NesEmulator.LoadRom(TestRomPaths.rom Rom) with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        (loaded :> ISystemPalette).SystemPalette <- codes
        let emu = loaded :> IEmulator

        let run n =
            for _ in 1..n do
                emu.RunFrame()

        run 60

        for _ in 1..presses do
            emu.SetInput(0, 1uy)
            run 3
            emu.SetInput(0, 0uy)
            run 10

        emu

[<Fact>]
let ``逆引きのパレットは、強調で色が変わる 448 通りと $xE・$xF の 8 色がすべて別の色になる`` () =
    let colors = Palette.tinted false codes

    let expected =
        [ 0..511 ] |> List.filter (fun i -> i &&& 0x0F < 0x0E || i < 64) |> List.length

    colors |> Array.distinct |> Array.length |> should equal expected
    lookup.Count |> should equal expected

// 色は 16 コマごとに変わり、192 コマで 1 巡する
[<RomFact(Rom); Trait("Category", "Rom")>]
let ``tvpassfail の 1 画面目は、色が 1 巡する 192 コマの出力が、合格した出力と同じ`` () =
    let emu = start 1

    let frames =
        Array.init 192 (fun _ ->
            emu.RunFrame()
            entries emu.FrameBuffer)
        |> Array.concat

    hex frames
    |> should equal "a25fd820ccaf456f1fda16f3f0003906298c871fb2e203d923371d88de7a96fd"

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``tvpassfail の 2 画面目は、合格した出力と同じ`` () =
    let emu = start 2

    hex (entries emu.FrameBuffer)
    |> should equal "d2e7b39866e04efb316b3dc3fffbe0033932f6f009ba97e281da53615ce2e91d"
