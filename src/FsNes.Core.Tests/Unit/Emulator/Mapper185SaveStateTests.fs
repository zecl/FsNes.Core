module FsNes.Core.Tests.Unit.Emulator.Mapper185SaveStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Emulator

[<Fact>]
let ``protect 状態が save-state で round-trip する（無効側）`` () =
    let st =
        CnromProtect
            { ChrBank = 0
              ChrEnabled = false
              LockedReads = 1 }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | CnromProtect s ->
        s.ChrEnabled |> should equal false
        s.LockedReads |> should equal 1
    | other -> failwithf "expected CnromProtect, got %A" other

[<Fact>]
let ``protect 状態が save-state で round-trip する（有効側）`` () =
    let st =
        CnromProtect
            { ChrBank = 3
              ChrEnabled = true
              LockedReads = 0 }

    match SaveState.mapperFromDto (SaveState.mapperToDto st) with
    | CnromProtect s ->
        s.ChrEnabled |> should equal true
        s.ChrBank |> should equal 3
    | other -> failwithf "expected CnromProtect, got %A" other

[<Fact>]
let ``185 は DTO 共有相手の CNROM(3) に化けない`` () =
    match
        SaveState.mapperFromDto (
            SaveState.mapperToDto (
                CnromProtect
                    { ChrBank = 1
                      ChrEnabled = false
                      LockedReads = 0 }
            )
        )
    with
    | CnromProtect _ -> ()
    | other -> failwithf "185 が別 case に化けた: %A" other

[<Fact>]
let ``CNROM(3) は 185 に化けない（逆方向）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (Cnrom { ChrBank = 2 })) with
    | Cnrom s -> s.ChrBank |> should equal 2
    | other -> failwithf "CNROM が別 case に化けた: %A" other

[<Fact>]
let ``JFxx(87) は 185 に化けない（同フィールドを使う 3 つ目の case）`` () =
    match SaveState.mapperFromDto (SaveState.mapperToDto (JalecoJfxx { ChrBank = 2 })) with
    | JalecoJfxx s -> s.ChrBank |> should equal 2
    | other -> failwithf "JFxx が別 case に化けた: %A" other

// submapper 5。起動直後は CHR が切り離されていて、プログラムが $9000 に 1 を書くとつながる。
let private rom: byte[] =
    let header = Array.zeroCreate<byte> 16

    [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0x90uy; 0xB8uy; 0x50uy |]
    |> Array.iteri (fun i b -> header.[i] <- b)

    let prg = Array.create (32 * 1024) 0xFFuy

    [| 0xA9uy; 0x01uy; 0x8Duy; 0x00uy; 0x90uy; 0x4Cuy; 0x05uy; 0x80uy |]
    |> Array.iteri (fun i b -> prg.[i] <- b)

    prg.[0x7FFC] <- 0x00uy
    prg.[0x7FFD] <- 0x80uy
    Array.concat [ header; prg; Array.create (8 * 1024) 0xEAuy ]

let private machineAfter (steps: int) : NesMachine =
    match NesMachine.loadRomBytes rom with
    | Ok machine ->
        for _ in 1..steps do
            match NesMachine.step machine with
            | Ok _ -> ()
            | Error e -> failwithf "命令で落ちた: %A" e

        machine
    | Error e -> failwithf "ROM を読めない: %A" e

[<Theory>]
[<InlineData(0, 3, 0xEAuy)>]
[<InlineData(3, 0, 0x01uy)>]
let ``保護の状態が違うセーブを読むと、CHR の読みもセーブの側に揃う`` (before: int, saved: int, expected: byte) =
    let machine = machineAfter before
    let source = machineAfter saved
    let sourceBus = NesMachine.ppuBus source
    sourceBus.Read 0x0000us |> should equal expected
    (NesMachine.ppuBus machine).Read 0x0000us |> should not' (equal expected)

    match SaveState.applyDto machine (SaveState.toDto source) with
    | Ok restored ->
        let bus = NesMachine.ppuBus restored
        bus.ChrProtected |> should equal sourceBus.ChrProtected

        for address in [ 0x0000us; 0x0FFFus; 0x1000us; 0x1FFFus ] do
            bus.Read address |> should equal (sourceBus.Read address)
    | Error e -> failwithf "セーブを読めない: %s" e
