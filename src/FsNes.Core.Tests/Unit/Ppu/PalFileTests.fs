module FsNes.Core.Tests.Unit.Ppu.PalFileTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support.PadRom

// 既定を往復させて同じ画になることと、1 色だけ変えるとその色の画素だけ変わることを、対で見る。前者だけでは、ファイルの色を使っていなくても通る

/// パレットを当てて 30 コマ回したあとの画
let private frameWith (palette: uint32[]) : uint32[] =
    let e =
        match NesEmulator.LoadRomBytes(rom ()) with
        | Ok e -> e :> IEmulator
        | Error err -> failwithf "%A" err

    (e :?> ISystemPalette).SystemPalette <- palette

    for _ in 1..30 do
        e.RunFrame()

    Array.copy e.FrameBuffer

let private parsed (bytes: byte[]) =
    match PalFile.parse bytes with
    | Ok p -> p
    | Error m -> failwith m

[<Fact>]
let ``既定のパレットを 192 バイトに書き出して読み戻すと、同じ色で同じ画`` () =
    let bytes = PalFile.toBytes Palette.nesColors
    bytes.Length |> should equal 192
    parsed bytes |> should equal Palette.nesColors
    frameWith (parsed bytes) |> should equal (frameWith Palette.nesColors)

[<Fact>]
let ``1 色だけ変えたファイルでは、その色の画素だけが変わる`` () =
    let before = frameWith Palette.nesColors
    // 画に出ていて、パレットの中で 1 つしかない色を選ぶ
    let i =
        Palette.nesColors
        |> Array.findIndex (fun c ->
            Array.contains c before
            && (Palette.nesColors |> Array.filter ((=) c) |> Array.length) = 1)

    let target = Palette.nesColors.[i]
    let bytes = PalFile.toBytes Palette.nesColors
    bytes.[i * 3] <- 0x12uy
    bytes.[i * 3 + 1] <- 0x34uy
    bytes.[i * 3 + 2] <- 0x56uy

    let after = frameWith (parsed bytes)

    Array.zip before after
    |> Array.forall (fun (b, a) -> if b = target then a = 0xFF123456u else a = b)
    |> should equal true

[<Fact>]
let ``512 色のファイルは頭の 64 色（強調なし）を使う`` () =
    let bytes =
        Array.append (PalFile.toBytes Palette.vivid) (Array.create (1536 - 192) 0xFFuy)

    parsed bytes |> should equal Palette.vivid

[<Fact>]
let ``大きさが合わないファイルは、大きさを添えて断る`` () =
    for n in [ 0; 191; 193; 1535 ] do
        match PalFile.parse (Array.zeroCreate n) with
        | Error m -> m |> should haveSubstring (string n)
        | Ok _ -> failwithf "%d バイトを読んでしまった" n
