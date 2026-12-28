module FsNes.Core.Tests.Integration.Emulator.RomShapeTests

open System
open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Emulator

let private ines (mapper: int) (prgBanks: int) (chrBanks: int) (seed: int) =
    let rng = Random(seed)
    let nes2 = mapper > 255
    let h = Array.zeroCreate<byte> 16
    h.[0] <- 0x4Euy
    h.[1] <- 0x45uy
    h.[2] <- 0x53uy
    h.[3] <- 0x1Auy
    h.[4] <- byte prgBanks
    h.[5] <- byte chrBanks
    h.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    h.[7] <- byte ((mapper &&& 0xF0) ||| (if nes2 then 0x08 else 0))

    if nes2 then
        h.[8] <- byte ((mapper >>> 8) &&& 0x0F)

    let body = Array.zeroCreate<byte> (prgBanks * 16384 + chrBanks * 8192)
    rng.NextBytes body
    Array.append h body

[<Fact>]
let ``PRG が空の ROM はマシンを作る前に EmptyPrgRom で断る`` () =
    match NesMachine.loadRomBytes (ines 0 0 1 1) with
    | Error INes.EmptyPrgRom -> ()
    | r -> failwithf "expected EmptyPrgRom, got %A" r

[<Fact>]
let ``CHR-ROM が要るマッパーで CHR が 0 なら ChrRomRequired で断る`` () =
    for m in [ 72; 78; 92 ] do
        match NesMachine.loadRomBytes (ines m 2 0 1) with
        | Error(INes.ChrRomRequired n) -> n |> should equal m
        | r -> failwithf "mapper %d: expected ChrRomRequired, got %A" m r

        match NesMachine.loadRomBytes (ines m 2 1 1) with
        | Ok _ -> ()
        | Error e -> failwithf "mapper %d with CHR-ROM: %A" m e

[<Fact>]
let ``対応するどのマッパーでも、読めた ROM は乱数の中身で回しても例外を出さない`` () =
    let supported =
        [ 0..559 ]
        |> List.filter (fun m -> Result.isOk (NesMachine.loadRomBytes (ines m 2 1 0)))

    supported.Length |> should be (greaterThan 50)

    for m in supported do
        for prg in [ 1; 2; 3 ] do
            for chr in [ 0; 1 ] do
                let seed = m * 100 + prg * 10 + chr

                match NesMachine.loadRomBytes (ines m prg chr seed) with
                | Error _ -> ()
                | Ok machine ->
                    let mutable i = 0
                    let mutable go = true

                    try
                        while go && i < 5_000 do
                            match NesMachine.stepInPlace machine with
                            | ValueNone -> i <- i + 1
                            | ValueSome _ -> go <- false
                    with e ->
                        failwithf "mapper %d prg %d chr %d seed %d step %d: %s" m prg chr seed i (e.ToString())
