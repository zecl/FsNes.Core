module FsNes.Core.Tests.Unit.Mapper.Mapper1WramTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator

// 仕様: https://www.nesdev.org/wiki/MMC1 （SXROM の 32 KB の WRAM）

let private rom (flags6Low: byte) (byte10: byte) =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 32uy
    header.[6] <- 0x10uy ||| flags6Low
    header.[7] <- 0x08uy
    header.[10] <- byte10
    Array.append header (Array.init (32 * 0x4000) (fun i -> byte (i / 0x4000)))

let private load (data: byte[]) =
    match NesMachine.loadRomBytes data with
    | Ok m -> m
    | Error e -> failwithf "load failed: %A" e

let private reg (m: NesMachine) (address: uint16) (value: int) =
    for bit in 0..4 do
        NesMachine.write m address (byte ((value >>> bit) &&& 1))

let private selectWram (m: NesMachine) (bank: int) = reg m 0xA000us (bank <<< 2)

let private fill (m: NesMachine) =
    for bank in 0..3 do
        selectWram m bank
        NesMachine.write m 0x6000us (byte (0x10 + bank))
        NesMachine.poke m 0x7FFFus (byte (0x20 + bank)) |> should equal true

let private readAll (m: NesMachine) =
    [ for bank in 0..3 do
          selectWram m bank
          NesMachine.peek m 0x6000us |> should equal (NesMachine.read m 0x6000us)
          NesMachine.read m 0x6000us, NesMachine.read m 0x7FFFus ]

let private separate =
    [ 0x10uy, 0x20uy; 0x11uy, 0x21uy; 0x12uy, 0x22uy; 0x13uy, 0x23uy ]

[<Theory>]
[<InlineData(0x09uy)>]
[<InlineData(0x90uy)>]
[<InlineData(0x88uy)>]
let ``32 KB の WRAM は、CHR レジスタの bit 3-2 で 8 KB ずつ切り替わる`` (byte10: byte) =
    let m = load (rom 0x02uy byte10)
    fill m
    readAll m |> should equal separate

[<Fact>]
let ``WRAM のバンクは、PRG の外側のバンクと CHR レジスタの残りの bit では動かない`` () =
    let m = load (rom 0x02uy 0x90uy)
    fill m

    for rest in [ 0x00; 0x01; 0x02; 0x10; 0x13 ] do
        reg m 0xA000us (rest ||| (2 <<< 2))
        NesMachine.read m 0x6000us |> should equal 0x12uy

    NesMachine.read m 0x8000us |> should equal 16uy

[<Theory>]
[<InlineData(0x07uy)>]
[<InlineData(0x70uy)>]
[<InlineData(0x08uy)>]
let ``WRAM が 32 KB でなければ、CHR レジスタで切り替わらない`` (byte10: byte) =
    let m = load (rom 0x02uy byte10)
    fill m
    readAll m |> should equal (List.replicate 4 (0x13uy, 0x23uy))

[<Fact>]
let ``32 KB の WRAM は、電池のセーブとステートの両方で全部のバンクが残る`` () =
    let data = rom 0x02uy 0x90uy
    let m = load data
    fill m

    let battery = NesMachine.trySaveBattery m |> Option.get
    battery.Length |> should equal 0x8000
    let fromBattery = load data
    NesMachine.tryLoadBattery fromBattery battery |> should equal true
    readAll fromBattery |> should equal separate

    selectWram m 1

    match SaveState.applyChecked (load data) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok restored ->
        NesMachine.read restored 0x6000us |> should equal 0x11uy
        readAll restored |> should equal separate
