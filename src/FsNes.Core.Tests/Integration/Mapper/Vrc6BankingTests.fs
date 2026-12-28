module FsNes.Core.Tests.Integration.Mapper.Vrc6BankingTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Mapper

let private ChrRegisters = [| "01234567"; "00112233"; "01234455"; "01234455" |]

let private NtRegisters =
    [| "6677"; "4567"; "6767"; "6767"; "6767"; "4567"; "6677"; "6677" |]

let private NtLowBits =
    [| "0101"
       "----"
       "----"
       "0011"
       "0011"
       "----"
       "----"
       "0101"
       "0000"
       "----"
       "----"
       "1111"
       "1111"
       "----"
       "----"
       "0000" |]

let private rom (mapper: int) : byte[] =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 32uy |] 0 header 0 6
    header.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    header.[7] <- byte (mapper &&& 0xF0)

    Array.concat
        [ header
          Array.zeroCreate 0x8000
          Array.init 0x40000 (fun i -> byte (i / 0x400)) ]

let private load (mapper: int) : NesEmulator =
    match NesEmulator.LoadRomBytes(rom mapper) with
    | Error e -> failwithf "%A" e
    | Ok emu -> emu

let private write (emu: NesEmulator) (addr: int) (value: int) : unit =
    let addr =
        if emu.Machine |> NesMachine.cartridge |> _.Header.Mapper = 26 then
            (addr &&& 0xFFFC) ||| ((addr &&& 1) <<< 1) ||| ((addr >>> 1) &&& 1)
        else
            addr

    NesMachine.write emu.Machine (uint16 addr) (byte value)

let private fillCiram (emu: NesEmulator) : unit =
    (NesMachine.ppuBus emu.Machine).LoadVram(Array.init 0x800 (fun i -> if i < 0x400 then 0xA0uy else 0xB1uy))

let private setChr (emu: NesEmulator) (banks: int[]) : unit =
    banks
    |> Array.iteri (fun i b -> write emu (0xD000 + (i / 4) * 0x1000 + i % 4) b)

let private seen (emu: NesEmulator) : int[] =
    let ppuBus = NesMachine.ppuBus emu.Machine

    Array.init 12 (fun i ->
        let at = i * 0x400
        let first = ppuBus.Read(uint16 at)
        Assert.Equal(first, ppuBus.Read(uint16 (at + 0x3FF)))
        Assert.Equal(first, ppuBus.Peek(uint16 at))
        int first)

let private digit (c: char) : int = int c - int '0'

let private expected (b003: int) (banks: int[]) : int[] =
    let fixedLow = b003 &&& 0x20 <> 0

    let chr =
        ChrRegisters.[b003 &&& 3]
        |> Seq.mapi (fun i c ->
            let registers = ChrRegisters.[b003 &&& 3]
            let isPair = registers |> Seq.filter ((=) c) |> Seq.length = 2
            let bank = banks.[digit c]
            if isPair && fixedLow then bank / 2 * 2 + i % 2 else bank)

    let nt =
        Seq.zip NtRegisters.[b003 &&& 7] NtLowBits.[b003 &&& 15]
        |> Seq.map (fun (register, low) ->
            let bank = banks.[digit register]

            let bank =
                if fixedLow && low <> '-' then
                    bank / 2 * 2 + digit low
                else
                    bank

            if b003 &&& 0x10 <> 0 then bank
            elif bank % 2 = 0 then 0xA0
            else 0xB1)

    Seq.append chr nt |> Array.ofSeq

let private BankSets =
    [ [| 0; 2; 4; 6; 8; 10; 12; 14 |]
      [| 1; 3; 5; 7; 9; 11; 13; 15 |]
      [| 0x80; 0x93; 0xA5; 0xB6; 0xC8; 0xDB; 0xEC; 0xFF |]
      [| 0xFF; 0xEE; 0x7D; 0x6C; 0x5B; 0x4A; 0x39; 0x28 |] ]

[<Theory>]
[<InlineData(24)>]
[<InlineData(26)>]
let ``$B003 の 64 通りで、CHR の 8 つの窓とネームテーブルの 4 つの窓が表のとおりに見える`` (mapper: int) =
    let emu = load mapper
    fillCiram emu

    for banks in BankSets do
        setChr emu banks

        for b003 in 0x00..0x3F do
            write emu 0xB003 b003
            Assert.Equal<int[]>(expected b003 banks, seen emu)

[<Fact>]
let ``CHR のレジスタを書くと、ネームテーブルの見え方も変わる`` () =
    let emu = load 24
    fillCiram emu

    for b003 in [ 0x01; 0x11; 0x31; 0x12; 0x17 ] do
        setChr emu BankSets.[0]
        write emu 0xB003 b003

        for banks in BankSets do
            setChr emu banks
            Assert.Equal<int[]>(expected b003 banks, seen emu)

[<Fact>]
let ``CIRAM の窓には書けて、CHR ROM の窓には書けない`` () =
    let emu = load 24
    let ppuBus = NesMachine.ppuBus emu.Machine
    setChr emu BankSets.[1]
    write emu 0xB003 0x01
    ppuBus.Write(0x2000us, 0x5Auy)
    Assert.Equal(0x5Auy, (ppuBus.SnapshotVram()).[0x400])
    write emu 0xB003 0x11
    ppuBus.Write(0x2000us, 0x66uy)
    Assert.Equal(9uy, ppuBus.Read 0x2000us)
    Assert.Equal(0x5Auy, (ppuBus.SnapshotVram()).[0x400])

[<Fact>]
let ``セーブを戻すと、$B003 のどの値でも同じ見え方になる`` () =
    for b003 in 0x00..0xFF do
        let emu = load 24
        fillCiram emu
        setChr emu BankSets.[2]
        write emu 0xB003 b003
        let saved = (emu :> ISaveState).SaveState()
        setChr emu BankSets.[1]
        write emu 0xB003 (b003 ^^^ 0xBF)
        (emu :> ISaveState).LoadState saved
        Assert.Equal<int[]>(expected b003 BankSets.[2], seen emu)
        Assert.Equal((b003 &&& 0x80 <> 0), Mapper.prgRamEnabled (NesMachine.mapper emu.Machine))

[<Fact>]
let ``モードの欄が無かったころのセーブは、モード 0 のミラーとして読む`` () =
    for mirrorInt, b003 in [ 0, 0x24; 1, 0x20; 2, 0x28; 3, 0x2C ] do
        for enabled, bit7 in [ false, 0x00; true, 0x80 ] do
            let dto =
                { SaveState.mapperToDto (NesMachine.mapper (load 24).Machine) with
                    Vrc6MirrorInt = mirrorInt
                    Vrc6PrgRamEnable = enabled }

            match SaveState.mapperFromDto dto with
            | Vrc6(s, _, _, _) -> Assert.Equal(byte (b003 ||| bit7), s.Banking)
            | other -> failwithf "%A" other

            let emu = load 24
            write emu 0xB003 (b003 ||| bit7)
            Assert.Equal(mirrorInt, (SaveState.mapperToDto (NesMachine.mapper emu.Machine)).Vrc6MirrorInt)

[<Fact>]
let ``前の版が読み違える $B003 のときだけ、セーブの版が 25 になる`` () =
    for b003 in 0x00..0xFF do
        let emu = load 24
        write emu 0xB003 b003
        let version = if b003 &&& 0x33 = 0x20 then 24 else 25
        Assert.Equal($"{b003:X2} {version}", $"{b003:X2} {(SaveState.toDto emu.Machine).FormatVersion}")

[<Fact>]
let ``版 24〜28 のセーブは読めて、23 と 29 は断る`` () =
    for version, readable in [ 23, false; 24, true; 25, true; 26, true; 27, true; 28, true; 29, false ] do
        let emu = load 24
        setChr emu BankSets.[2]
        write emu 0xB003 0x24

        let dto =
            { SaveState.toDto emu.Machine with
                FormatVersion = version }

        let other = load 24
        write other 0xB003 0x13

        let viaBytes =
            SaveState.deserialize (SaveState.serialize dto)
            |> Result.bind (SaveState.applyDto other.Machine)

        Assert.Equal($"{version} {readable}", $"{version} {Result.isOk viaBytes}")
        Assert.Equal($"{version} {readable}", $"{version} {Result.isOk (SaveState.applyDto other.Machine dto)}")

        match viaBytes with
        | Ok machine ->
            match NesMachine.mapper machine with
            | Vrc6(s, _, _, _) -> Assert.Equal(0x24uy, s.Banking)
            | mapper -> failwithf "%A" mapper
        | Error _ -> ()
