module FsNes.Core.Tests.Integration.Mapper.VrcBoardTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private rom (mapper: int) (submapper: int option) : byte[] =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 16uy |] 0 header 0 6
    header.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    header.[7] <- byte (mapper &&& 0xF0)

    match submapper with
    | Some s ->
        header.[7] <- header.[7] ||| 0x08uy
        header.[8] <- byte (s <<< 4)
    | None -> ()

    Array.concat
        [ header
          Array.init 0x20000 (fun i -> byte (i / 0x2000))
          Array.init 0x20000 (fun i -> byte (i / 0x400)) ]

let private load (mapper: int) (submapper: int option) : NesEmulator =
    match NesEmulator.LoadRomBytes(rom mapper submapper) with
    | Error e -> failwithf "%A" e
    | Ok emu -> emu

let private write (emu: NesEmulator) (addr: int) (value: int) : unit =
    NesMachine.write emu.Machine (uint16 addr) (byte value)

let private read (emu: NesEmulator) (addr: int) : int =
    int (NesMachine.read emu.Machine (uint16 addr))

let private tile (emu: NesEmulator) : int =
    int ((NesMachine.ppuBus emu.Machine).Read 0us)

let private mirror (emu: NesEmulator) : NametableMirror = (NesMachine.ppuBus emu.Machine).Mirror

let private withOpenBus (emu: NesEmulator) (value: int) (addr: int) : int =
    write emu 0x0000 value
    read emu addr

let private Wirings =
    [ 21, Some 1, 1, 2
      21, Some 2, 6, 7
      22, Some 0, 1, 0
      23, Some 1, 0, 1
      23, Some 2, 2, 3
      23, Some 3, 0, 1
      25, Some 1, 1, 0
      25, Some 2, 3, 2
      25, Some 3, 1, 0 ]

[<Fact>]
let ``submapper のある基板は、その番地の線だけを見る`` () =
    for mapper, submapper, a0, a1 in Wirings do
        for line in 0..7 do
            let emu = load mapper submapper
            write emu 0xB000 0x06
            write emu (0xB000 ||| (1 <<< line)) 0x01

            let expected =
                if line = a0 then 0x16
                elif line = a1 then 0x06
                else 0x01

            let expected = if mapper = 22 then expected >>> 1 else expected
            Assert.Equal($"{mapper} {submapper} {line} {expected}", $"{mapper} {submapper} {line} {tile emu}")

[<Theory>]
[<InlineData(21, 1, 2, 6, 7)>]
[<InlineData(23, 0, 1, 2, 3)>]
[<InlineData(25, 1, 0, 3, 2)>]
let ``submapper が 0 か無いときは、2 組の線の両方を見る`` (mapper: int, a0: int, a1: int, b0: int, b1: int) =
    for submapper in [ None; Some 0 ] do
        for high, second in [ a0, a1; b0, b1 ] do
            let emu = load mapper submapper
            write emu 0xB000 0x06
            write emu (0xB000 ||| (1 <<< high)) 0x01
            write emu (0xB000 ||| (1 <<< second)) 0x05
            Assert.Equal(0x16, tile emu)

[<Theory>]
[<InlineData(22, 0, true)>]
[<InlineData(23, 3, true)>]
[<InlineData(25, 3, true)>]
[<InlineData(21, 1, false)>]
[<InlineData(23, 1, false)>]
[<InlineData(23, 2, false)>]
[<InlineData(25, 1, false)>]
[<InlineData(25, 2, false)>]
let ``VRC2 のミラーは bit0 だけを見て、PRG の入れ替えと IRQ は無い`` (mapper: int, submapper: int, isVrc2: bool) =
    let emu = load mapper (Some submapper)
    write emu 0x9000 0xFF
    Assert.Equal((if isVrc2 then Horizontal else SingleScreenUpper), mirror emu)

    write emu 0x8000 3

    for line in 0..7 do
        write emu (0x9000 ||| (1 <<< line)) 0x02

    Assert.Equal((if isVrc2 then 3 else 14), read emu 0x8000)

    for line in 0..7 do
        write emu (0xF000 ||| (1 <<< line)) 0x06

    match NesMachine.mapper emu.Machine with
    | Vrc(_, _, irq) -> Assert.Equal(not isVrc2, (irq.FullSnapshot()) <> (VrcIrq().FullSnapshot()))
    | other -> failwithf "%A" other

[<Theory>]
[<InlineData(22, 0)>]
[<InlineData(23, 3)>]
let ``VRC2 の $6000-$6FFF は、bit0 だけ覚えて残りはオープンバス`` (mapper: int, submapper: int) =
    let emu = load mapper (Some submapper)

    for value in [ 0x01; 0xFE; 0xFF; 0x00 ] do
        for at in [ 0x6000; 0x6100; 0x6FFF ] do
            write emu at value

            for where in [ 0x6000; 0x6ABC; 0x6FFF ] do
                Assert.Equal(0x5A ||| (value &&& 1), withOpenBus emu 0x5A where)
                Assert.Equal(0xA4 ||| (value &&& 1), withOpenBus emu 0xA5 where)
                write emu 0x0000 0x5A
                Assert.Equal(0x5A ||| (value &&& 1), int (NesMachine.peek emu.Machine (uint16 where)))

            write emu 0x7000 (value ^^^ 1)
            Assert.Equal(0x5A, withOpenBus emu 0x5A 0x7000)
            Assert.Equal(0x5A ||| (value &&& 1), withOpenBus emu 0x5A 0x6000)

[<Fact>]
let ``ラッチは $9002 の書き込みで変わらず、セーブで戻る`` () =
    let emu = load 23 (Some 3)
    write emu 0x6000 1
    write emu 0x9002 0
    let saved = (emu :> ISaveState).SaveState()
    write emu 0x6000 0
    Assert.Equal(0x5A, withOpenBus emu 0x5A 0x6000)
    (emu :> ISaveState).LoadState saved
    Assert.Equal(0x5B, withOpenBus emu 0x5A 0x6000)
    write emu 0x9000 0xFF
    Assert.Equal(Horizontal, mirror emu)

[<Fact>]
let ``VRC2c の RAM は 8 KB をいつも読み書きできる`` () =
    let emu = load 25 (Some 3)
    write emu 0x6000 0xC3
    write emu 0x7FFF 0x3C

    for line in 0..3 do
        write emu (0x9000 ||| (1 <<< line)) 0

    Assert.Equal(0xC3, read emu 0x6000)
    Assert.Equal(0x3C, read emu 0x7FFF)

[<Theory>]
[<InlineData(21, -1, false)>]
[<InlineData(21, 1, false)>]
[<InlineData(21, 2, false)>]
[<InlineData(23, -1, true)>]
[<InlineData(23, 0, true)>]
[<InlineData(23, 1, false)>]
[<InlineData(23, 2, false)>]
[<InlineData(25, -1, true)>]
[<InlineData(25, 0, true)>]
[<InlineData(25, 1, false)>]
[<InlineData(25, 2, false)>]
let ``基板が決まらない 23 と 25 は $9002 に書くまで RAM が見え、あとは bit0 で決まる`` (mapper: int, submapper: int, atStart: bool) =
    let submapper = if submapper < 0 then None else Some submapper
    let emu = load mapper submapper

    let control =
        match NesMachine.mapper emu.Machine with
        | Vrc(_, v, _) -> 0x9000 ||| (1 <<< v.A1Bits.[0])
        | other -> failwithf "%A" other

    write emu 0x6000 0xC3
    Assert.Equal((if atStart then 0xC3 else 0x5A), withOpenBus emu 0x5A 0x6000)
    write emu control 1
    write emu 0x6000 0x77
    Assert.Equal(0x77, withOpenBus emu 0x5A 0x6000)
    write emu control 0
    Assert.Equal(0x5A, withOpenBus emu 0x5A 0x6000)

[<Theory>]
[<InlineData(22, 0, 0x0F2)>]
[<InlineData(23, 3, 0x0F2)>]
[<InlineData(25, 3, 0x0F2)>]
[<InlineData(21, 1, 0x1F2)>]
[<InlineData(23, 1, 0x1F2)>]
[<InlineData(25, 1, 0x1F2)>]
let ``CHR のバンクは、VRC2 が 8 bit で VRC4 が 9 bit`` (mapper: int, submapper: int, bank: int) =
    let v = Vrc.variantForBoard mapper (Some submapper)
    let high = uint16 (0xB000 ||| (1 <<< v.A0Bits.[0]))
    let s = Vrc.write v (Vrc.write v Vrc.initial 0xB000us 0xF2uy) high 0xFFuy
    Assert.Equal(bank, s.Chr.[0])

let private asOldVrc4Save (emu: NesEmulator) (mirror: int) : SaveStateDto.SaveState =
    let dto = SaveState.toDto emu.Machine

    { dto with
        MirrorInt = mirror
        Mapper =
            { dto.Mapper with
                VrcMapper = 21
                VrcPrgLow = 3
                VrcPrgHigh = 5
                VrcChr = Array.init 8 (fun i -> 0x110 + 2 * i)
                VrcMirrorInt = mirror
                VrcPrgSwap = true
                VrcIrq =
                    { dto.Mapper.VrcIrq with
                        Latch = 0xFEuy
                        Counter = 0xFEuy
                        Enabled = true
                        CycleMode = true
                        Pending = true } } }

let private loadDto (emu: NesEmulator) (dto: SaveStateDto.SaveState) : unit =
    (emu :> ISaveState).LoadState(SaveState.serialize dto)

[<Theory>]
[<InlineData(22, 0, 0x08)>]
[<InlineData(23, 3, 0x10)>]
[<InlineData(25, 3, 0x10)>]
let ``VRC2 は、VRC4 として保存された前のセーブから、VRC2 に無い状態を引き継がない`` (mapper: int, submapper: int, firstTile: int) =
    for mirror, expected in [ 0, Horizontal; 1, Vertical; 2, Vertical; 3, Horizontal ] do
        let emu = load mapper (Some submapper)
        loadDto emu (asOldVrc4Save emu mirror)

        Assert.Equal<int list>([ 3; 5; 14; 15 ], [ for a in 0x8000..0x2000..0xE000 -> read emu a ])
        Assert.Equal(firstTile, tile emu)
        Assert.Equal(expected, NesMachine.ppuBus(emu.Machine).Mirror)

        match NesMachine.mapper emu.Machine with
        | Vrc(s, v, irq) ->
            Assert.Equal<int[]>(Array.init 8 (fun i -> 0x10 + 2 * i), s.Chr)
            Assert.Equal(expected, s.Mirror)
            Assert.Equal(Vrc.variantForBoard mapper (Some submapper), v)
            Assert.Equal(VrcIrq().FullSnapshot(), irq.FullSnapshot())
        | other -> failwithf "%A" other

[<Theory>]
[<InlineData(21, 1)>]
[<InlineData(23, 2)>]
[<InlineData(25, 0)>]
let ``VRC4 は、PRG の入れ替え・IRQ・1 画面のミラー・9 bit の CHR をセーブから戻す`` (mapper: int, submapper: int) =
    for mirror, expected in [ 2, SingleScreenLower; 3, SingleScreenUpper ] do
        let emu = load mapper (Some submapper)
        let dto = asOldVrc4Save emu mirror
        loadDto emu dto

        Assert.Equal<int list>([ 14; 5; 3; 15 ], [ for a in 0x8000..0x2000..0xE000 -> read emu a ])
        Assert.Equal(expected, NesMachine.ppuBus(emu.Machine).Mirror)

        match NesMachine.mapper emu.Machine with
        | Vrc(s, v, irq) ->
            Assert.Equal<int[]>(dto.Mapper.VrcChr, s.Chr)
            Assert.Equal(Vrc.variantForBoard mapper (Some submapper), v)
            Assert.True(irq.FullSnapshot().Enabled)
        | other -> failwithf "%A" other

[<Fact>]
let ``セーブの mapper の番号が違っても、CHR の窓は読み込む側の基板で決まる`` () =
    for mapper, submapper, saved, firstTile in [ 22, 0, 21, 0x08; 23, 3, 22, 0x10 ] do
        let emu = load mapper (Some submapper)
        let dto = asOldVrc4Save emu 1

        loadDto
            emu
            { dto with
                Mapper = { dto.Mapper with VrcMapper = saved } }

        Assert.Equal(firstTile, tile emu)

[<Theory>]
[<InlineData(23, 3, true, false, false, false)>]
[<InlineData(23, 3, true, true, false, true)>]
[<InlineData(23, 3, true, true, true, false)>]
[<InlineData(23, 3, false, false, false, true)>]
[<InlineData(25, 3, true, false, false, false)>]
[<InlineData(23, 1, true, false, false, true)>]
let ``CPU が拾い終えた IRQ は、VRC2 に無い IRQ だけを捨て、ほかは戻した直後に受け付ける``
    (mapper: int, submapper: int, vrcIrq: bool, frameIrq: bool, inhibit: bool, taken: bool)
    =
    let emu = load mapper (Some submapper)
    write emu 0x0000 0xEA
    let clean = SaveState.toDto emu.Machine
    let old = asOldVrc4Save emu 1

    loadDto
        emu
        { clean with
            Mapper = (if vrcIrq then old.Mapper else clean.Mapper)
            Cpu =
                { clean.Cpu with
                    PC = 0us
                    P = 0x20uy
                    IrqPending = true }
            Apu =
                { clean.Apu with
                    FrameIrq = frameIrq
                    FrameCounter =
                        { clean.Apu.FrameCounter with
                            IrqInhibit = inhibit } } }

    Assert.Equal(ValueNone, NesMachine.stepInPlace emu.Machine)
    Assert.Equal((if taken then 0x0F0Fus else 1us), (NesMachine.cpu emu.Machine).PC)
