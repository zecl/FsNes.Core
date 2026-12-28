module FsNes.Core.Tests.Unit.Cartridge.ChrRamSizeTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Emulator

let private rom (mapper: int) (nes2: bool) (byte11: byte) =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 2uy
    header.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    header.[7] <- byte (mapper &&& 0xF0) ||| (if nes2 then 0x08uy else 0uy)
    header.[11] <- byte11
    Array.append header (Array.zeroCreate<byte> (2 * 16 * 1024))

let private load (data: byte[]) =
    match NesMachine.loadRomBytes data with
    | Ok m -> m
    | Error e -> failwithf "load failed: %A" e

let private chrSize (data: byte[]) =
    (NesMachine.ppuBus (load data)).SnapshotChr().Length

[<Theory>]
[<InlineData(0x07uy, 0x2000)>]
[<InlineData(0x09uy, 0x8000)>]
[<InlineData(0x90uy, 0x8000)>]
[<InlineData(0x97uy, 0x2000)>]
[<InlineData(0x01uy, 0x2000)>]
[<InlineData(0x0Cuy, 0x40000)>]
[<InlineData(0x0Fuy, 0x40000)>]
let ``NES 2.0 の byte 11 の大きさで CHR RAM を作る`` (byte11: byte, size: int) =
    chrSize (rom 0 true byte11) |> should equal size

[<Fact>]
let ``iNES 1.0 と、byte 11 が 0 の NES 2.0 は 8 KB のまま`` () =
    chrSize (rom 0 false 0x09uy) |> should equal 0x2000
    chrSize (rom 0 true 0uy) |> should equal 0x2000

[<Fact>]
let ``mapper 13 と 96 の大きさは byte 11 で変わらない`` () =
    for byte11 in [ 0uy; 0x07uy; 0x0Cuy ] do
        chrSize (rom 13 true byte11) |> should equal 0x4000
        chrSize (rom 96 true byte11) |> should equal 0x8000

let private selectChr (m: NesMachine) (bank: int) =
    NesMachine.write m 0x8000us (byte (bank <<< 4))

let private fillBanks (m: NesMachine) =
    for bank in 0..3 do
        selectChr m bank
        (NesMachine.ppuBus m).Write(0x0123us, byte (bank + 1))

let private readBanks (m: NesMachine) =
    [ for bank in 0..3 do
          selectChr m bank
          (NesMachine.ppuBus m).Read 0x0123us ]

[<Fact>]
let ``mapper 11 は 32 KB の CHR RAM を 4 つのバンクに切り替える`` () =
    let m = load (rom 11 true 0x09uy)
    fillBanks m
    readBanks m |> should equal [ 1uy; 2uy; 3uy; 4uy ]

[<Fact>]
let ``mapper 11 の 8 KB の CHR RAM は、どのバンクを選んでも同じ 8 KB`` () =
    let m = load (rom 11 true 0x07uy)
    fillBanks m
    readBanks m |> should equal [ 4uy; 4uy; 4uy; 4uy ]

[<Fact>]
let ``32 KB の CHR RAM は、セーブを往復しても 4 つのバンクとも残る`` () =
    let data = rom 11 true 0x09uy
    let m = load data
    fillBanks m
    selectChr m 2

    match SaveState.applyChecked (load data) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok restored ->
        (NesMachine.ppuBus restored).Read 0x0123us |> should equal 3uy
        readBanks restored |> should equal [ 1uy; 2uy; 3uy; 4uy ]

[<Fact>]
let ``mapper 28 は byte 11 があればその大きさ、無ければ 32 KB にする`` () =
    chrSize (rom 28 true 0x07uy) |> should equal 0x2000
    chrSize (rom 28 true 0x09uy) |> should equal 0x8000
    chrSize (rom 28 true 0uy) |> should equal 0x8000
    chrSize (rom 28 false 0x07uy) |> should equal 0x8000

[<Fact>]
let ``mapper 28 の 8 KB の CHR RAM は、どのバンクを選んでも同じ 8 KB`` () =
    let m = load (rom 28 true 0x07uy)
    NesMachine.write m 0x5000us 0x00uy

    for bank in 0..3 do
        NesMachine.write m 0x8000us (byte bank)
        (NesMachine.ppuBus m).Write(0x0123us, byte (bank + 1))

    [ for bank in 0..3 do
          NesMachine.write m 0x8000us (byte bank)
          (NesMachine.ppuBus m).Read 0x0123us ]
    |> should equal [ 4uy; 4uy; 4uy; 4uy ]
