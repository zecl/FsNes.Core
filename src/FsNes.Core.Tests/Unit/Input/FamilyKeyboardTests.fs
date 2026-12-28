module FsNes.Core.Tests.Unit.Input.FamilyKeyboardTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private key (name: string) =
    match FamilyKeyboard.indexOf name with
    | Some i -> i
    | None -> failwithf "%s が無い" name

/// BASIC と同じ手順：0 行に戻してから、列 0 → 列 1 → 列 0（次の行）と書き、読めた 4 ビットを行ごとに並べる
let private scan (s: FamilyKeyboardState) : (int * byte) list =
    let mutable st = FamilyKeyboard.writeControl 0x05uy s

    [ for row in 0..9 do
          let low = FamilyKeyboard.read4017 st
          st <- FamilyKeyboard.writeControl 0x06uy st
          let high = FamilyKeyboard.read4017 st
          st <- FamilyKeyboard.writeControl 0x04uy st
          yield row, low
          yield row, high ]

[<Fact>]
let ``キーは 9 行 × 8 の 72 個で、名前は重ならない`` () =
    FamilyKeyboard.keys.Length |> should equal 72
    FamilyKeyboard.keys |> Array.distinct |> Array.length |> should equal 72
    key "F8" |> should equal 0
    key "Return" |> should equal 1
    key "Space" |> should equal 69
    key "Ins" |> should equal 71

[<Fact>]
let ``押したキーだけが、その行と列の bit (i+1) に 0 で読める`` () =
    let s =
        FamilyKeyboard.attached
        |> FamilyKeyboard.setKeys [ key "Return"; key "P"; key "Space" ]

    let all = 0x1Euy

    scan s
    |> should
        equal
        [ 0, all &&& ~~~0x04uy // Return は 0 行の 1 番目
          0, all
          1, all
          1, all
          2, all
          2, all &&& ~~~0x08uy // P は 2 行の 6 番目（列 1 の 2 番目）
          3, all
          3, all
          4, all
          4, all
          5, all
          5, all
          6, all
          6, all
          7, all
          7, all
          8, all
          8, all &&& ~~~0x04uy // Space は 8 行の 5 番目（列 1 の 1 番目）
          9, all
          9, all ]

[<Fact>]
let ``列 1 → 0 で次の行、10 行で 0 に戻る。bit0 はいつでも 0 行に戻す`` () =
    let mutable s = FamilyKeyboard.attached |> FamilyKeyboard.writeControl 0x05uy

    for expected in [ 1..9 ] @ [ 0; 1 ] do
        s <- s |> FamilyKeyboard.writeControl 0x06uy |> FamilyKeyboard.writeControl 0x04uy
        s.Row |> should equal expected

    // 列 0 のまま書いても進まない
    (FamilyKeyboard.writeControl 0x04uy s).Row |> should equal s.Row
    (FamilyKeyboard.writeControl 0x07uy s).Row |> should equal 0

[<Fact>]
let ``bit2 が 0 のあいだ、刺さっていないときは何も出さない`` () =
    let s = FamilyKeyboard.attached |> FamilyKeyboard.setKeys [ key "F8" ]

    FamilyKeyboard.read4017 (FamilyKeyboard.writeControl 0x01uy s)
    |> should equal 0uy

    FamilyKeyboard.read4017 (FamilyKeyboard.writeControl 0x05uy s)
    |> should equal 0x1Cuy

    let off =
        FamilyKeyboard.initial
        |> FamilyKeyboard.setKeys [ key "F8" ]
        |> FamilyKeyboard.writeControl 0x05uy

    FamilyKeyboard.read4017 off |> should equal 0uy
    off.Enabled |> should equal false

let private rom (expansion: byte) =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 1uy
    header.[5] <- 1uy
    header.[7] <- 0x08uy
    header.[15] <- expansion
    Array.concat [ header; Array.zeroCreate (16 * 1024); Array.zeroCreate (8 * 1024) ]

let private load (data: byte[]) =
    match NesEmulator.LoadRomBytes data with
    | Ok e -> e :> IExpansionInput
    | Error err -> failwithf "%A" err

[<Fact>]
let ``NES 2.0 の byte 15 が 0x23 なら刺さる。フロントからも刺せる`` () =
    (load (rom 0x23uy)).FamilyKeyboardAttached |> should equal true
    (load (rom 0uy)).FamilyKeyboardAttached |> should equal false
    let x = load (rom 0uy)
    x.FamilyKeyboardAttached <- true
    x.FamilyKeyboardAttached |> should equal true
    x.SetFamilyKeys [| key "A"; 999 |]

[<Fact>]
let ``bus を通すと $4017 の bit0 はパッド、bit1〜4 はキーボード`` () =
    let bus =
        match INes.parse (rom 0uy) with
        | Ok cart -> Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
        | Error err -> failwithf "%A" err

    bus.FamilyKeyboard.Attached |> should equal false
    Bus.write bus 0x4016us 0x05uy |> ignore
    let _, before = Bus.read bus 0x4017us
    before &&& 0x1Euy |> should equal 0uy

    bus.FamilyKeyboard <- FamilyKeyboard.attached |> FamilyKeyboard.setKeys [ key "Return" ]
    Bus.setInput bus 1 0x01uy
    Bus.write bus 0x4016us 0x05uy |> ignore
    Bus.write bus 0x4016us 0x04uy |> ignore
    let _, b = Bus.read bus 0x4017us
    b &&& 0x1Fuy |> should equal (0x1Auy ||| 0x01uy)

[<Fact>]
let ``iNES 1.0 でも content CRC32 の表に載っている Family BASIC (Japan) (v2.0a) は刺さる`` () =
    HeaderOverride.hasFamilyKeyboardC 0xF7606810u |> should equal true
    HeaderOverride.hasFamilyKeyboardC 0x0F141525u |> should equal false
