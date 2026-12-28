module FsNes.Core.Tests.Unit.Emulator.BatterySaveTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator

/// 合成 iNES ROM。battery は flags6 の bit1
let private mkInes (mapper: int) (hasBattery: bool) (prgKB: int) (chrKB: int) : byte[] =
    let prgBanks = prgKB / 16
    let chrBanks = chrKB / 8
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy // "NES\x1A"
    header.[4] <- byte prgBanks
    header.[5] <- byte chrBanks
    header.[6] <- byte (((mapper &&& 0x0F) <<< 4) ||| (if hasBattery then 0x02 else 0x00))
    header.[7] <- byte (mapper &&& 0xF0)

    Array.concat
        [ header
          Array.zeroCreate (prgBanks * 16384)
          Array.zeroCreate (chrBanks * 8192) ]

let private loadEmu (bytes: byte[]) : NesEmulator =
    match NesEmulator.LoadRomBytes bytes with
    | Ok e -> e
    | Error err -> failwithf "load failed: %A" err

[<Fact>]
let ``savPath は拡張子を .sav に置換する`` () =
    BatterySave.savPath "C:/roms/game.nes" |> should equal "C:/roms/game.sav"
    BatterySave.savPath "/x/y/game.nes" |> should equal "/x/y/game.sav"
    BatterySave.savPath "noext" |> should equal "noext.sav" // 拡張子なしは末尾に付与

[<Fact>]
let ``HasBattery+PrgRam: TrySaveBattery は PrgRam 8KB を返す`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    let cart = NesMachine.cartridge emu.Machine
    cart.PrgRam.[0] <- 0x42uy
    cart.PrgRam.[8191] <- 0x99uy

    match (emu :> IBatterySave).TrySaveBattery() with
    | Some b ->
        b.Length |> should equal 8192
        b.[0] |> should equal 0x42uy
        b.[8191] |> should equal 0x99uy
    | None -> failwith "expected Some(PrgRam)"

[<Fact>]
let ``TryLoadBattery は PrgRam へ注入する（round-trip 完全一致）`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    let src = Array.init 8192 (fun i -> byte (i &&& 0xFF))
    (emu :> IBatterySave).TryLoadBattery src |> should equal true
    (NesMachine.cartridge emu.Machine).PrgRam |> should equal src

[<Fact>]
let ``TryLoadBattery: len<expected は先頭のみ注入・残りは fresh の 0`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    (emu :> IBatterySave).TryLoadBattery [| 1uy; 2uy; 3uy |] |> should equal true
    let ram = (NesMachine.cartridge emu.Machine).PrgRam
    ram.[0] |> should equal 1uy
    ram.[2] |> should equal 3uy
    ram.[3] |> should equal 0uy

[<Fact>]
let ``TryLoadBattery: len>expected は先頭 expected のみ（余分無視・溢れない）`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    let src = Array.init 10000 (fun _ -> 0x7Fuy) // 8192 超
    (emu :> IBatterySave).TryLoadBattery src |> should equal true
    let ram = (NesMachine.cartridge emu.Machine).PrgRam
    ram.Length |> should equal 8192
    ram.[8191] |> should equal 0x7Fuy

[<Fact>]
let ``HasBattery=false: TrySaveBattery は None（.sav 書かない）`` () =
    let emu = loadEmu (mkInes 0 false 16 8)
    (emu :> IBatterySave).TrySaveBattery() |> should equal (None: byte[] option)

[<Fact>]
let ``HasBattery=false: TryLoadBattery は false（.sav 読まない）`` () =
    let emu = loadEmu (mkInes 0 false 16 8)

    (emu :> IBatterySave).TryLoadBattery(Array.zeroCreate 8192)
    |> should equal false

[<Fact>]
let ``Bandai: battery は EEPROM 256B（PrgRam 8KB でない＝誤保存しない）`` () =
    let emu = loadEmu (mkInes 16 true 16 8)

    match (emu :> IBatterySave).TrySaveBattery() with
    | Some b -> b.Length |> should equal 256
    | None -> failwith "expected Some(EEPROM)"

[<Fact>]
let ``Bandai: TryLoadBattery は EEPROM へ注入（PrgRam を触らない）`` () =
    let emu = loadEmu (mkInes 16 true 16 8)
    let src = Array.init 256 (fun i -> byte (i &&& 0xFF))
    (emu :> IBatterySave).TryLoadBattery src |> should equal true

    match (emu :> IBatterySave).TrySaveBattery() with
    | Some b -> b |> should equal src
    | None -> failwith "expected Some"

[<Fact>]
let ``NesMachine.trySaveBattery は PrgRam 8KB を返す`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    let cart = NesMachine.cartridge emu.Machine
    cart.PrgRam.[0] <- 0x42uy
    cart.PrgRam.[8191] <- 0x99uy

    match NesMachine.trySaveBattery emu.Machine with
    | Some b ->
        b.Length |> should equal 8192
        b.[0] |> should equal 0x42uy
        b.[8191] |> should equal 0x99uy
    | None -> failwith "expected Some(PrgRam)"

[<Fact>]
let ``NesMachine.tryLoadBattery は PrgRam へ注入する（round-trip 完全一致）`` () =
    let emu = loadEmu (mkInes 0 true 16 8)
    let src = Array.init 8192 (fun i -> byte (i &&& 0xFF))
    NesMachine.tryLoadBattery emu.Machine src |> should equal true
    (NesMachine.cartridge emu.Machine).PrgRam |> should equal src

[<Fact>]
let ``NesMachine.trySaveBattery は非 battery で None（.sav 書かない）`` () =
    let emu = loadEmu (mkInes 0 false 16 8)
    NesMachine.trySaveBattery emu.Machine |> should equal (None: byte[] option)

[<Fact>]
let ``NesMachine.tryLoadBattery は非 battery で false`` () =
    let emu = loadEmu (mkInes 0 false 16 8)

    NesMachine.tryLoadBattery emu.Machine (Array.zeroCreate 8192)
    |> should equal false

[<Fact>]
let ``NesMachine.trySaveBattery は Bandai で EEPROM 256B（PrgRam でない）`` () =
    let emu = loadEmu (mkInes 16 true 16 8)

    match NesMachine.trySaveBattery emu.Machine with
    | Some b -> b.Length |> should equal 256
    | None -> failwith "expected Some(EEPROM)"

// Bandai の EEPROM は I2C で別につながるので、iNES ヘッダーの battery bit が 0 の ROM でも保存する

[<Fact>]
let ``NesMachine.trySaveBattery は Bandai を header battery bit 0 でも EEPROM 256B 返す`` () =
    let emu = loadEmu (mkInes 16 false 16 8)

    match NesMachine.trySaveBattery emu.Machine with
    | Some b -> b.Length |> should equal 256
    | None -> failwith "expected Some(EEPROM)＝header battery bit 0 でも Bandai は保存する"

[<Fact>]
let ``NesMachine.tryLoadBattery は Bandai を header battery bit 0 でも EEPROM 注入（true・round-trip）`` () =
    let emu = loadEmu (mkInes 16 false 16 8)
    let src = Array.init 256 (fun i -> byte (i &&& 0xFF))
    NesMachine.tryLoadBattery emu.Machine src |> should equal true

    match NesMachine.trySaveBattery emu.Machine with
    | Some b -> b |> should equal src
    | None -> failwith "expected Some"

// mapper 153 は EEPROM を持たず、$6000-$7FFF の 8KB SRAM が電池で残る

[<Fact>]
let ``mapper153: battery は 8KB PrgRam（EEPROM 256B でない）`` () =
    let emu = loadEmu (mkInes 153 true 128 0)
    let cart = NesMachine.cartridge emu.Machine
    cart.PrgRam.[0] <- 0xA5uy
    cart.PrgRam.[8191] <- 0x5Auy

    match (emu :> IBatterySave).TrySaveBattery() with
    | None -> failwith "153 は battery を保存すべき"
    | Some b ->
        b.Length |> should equal 8192
        b.[0] |> should equal 0xA5uy
        b.[8191] |> should equal 0x5Auy

[<Fact>]
let ``mapper153: TryLoadBattery は PrgRam へ注入される`` () =
    let emu = loadEmu (mkInes 153 true 128 0)
    let data = Array.create 8192 0x77uy
    (emu :> IBatterySave).TryLoadBattery data |> should equal true
    let cart = NesMachine.cartridge emu.Machine
    cart.PrgRam.[0] |> should equal 0x77uy
    cart.PrgRam.[4096] |> should equal 0x77uy

[<Fact>]
let ``mapper153: save→load 往復で SRAM 内容が戻る`` () =
    let emu1 = loadEmu (mkInes 153 true 128 0)
    let cart1 = NesMachine.cartridge emu1.Machine

    for i in 0..255 do
        cart1.PrgRam.[i] <- byte i

    let saved = ((emu1 :> IBatterySave).TrySaveBattery()).Value

    let emu2 = loadEmu (mkInes 153 true 128 0)
    (emu2 :> IBatterySave).TryLoadBattery saved |> should equal true
    let cart2 = NesMachine.cartridge emu2.Machine

    for i in 0..255 do
        cart2.PrgRam.[i] |> should equal (byte i)

[<Fact>]
let ``sub5(mapper16) の battery は EEPROM 256B`` () =
    let emu = loadEmu (mkInes 16 false 128 128)

    match (emu :> IBatterySave).TrySaveBattery() with
    | None -> failwith "Bandai(16) は EEPROM を常に保存する"
    | Some b -> b.Length |> should equal 256
