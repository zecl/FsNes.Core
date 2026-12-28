module FsNes.Core.Tests.Unit.Mapper.Mapper28Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Emulator

// 仕様: https://www.nesdev.org/wiki/INES_Mapper_028

let private prgBanks = 32

let private cart =
    { Header =
        { Mapper = 28
          PrgBanks = prgBanks
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (prgBanks * 0x4000) (fun i -> byte (i / 0x4000))
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus () =
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror, Mapper28.ChrRamSize)
    Bus.create cart (Mapper.create cart |> Option.get) (PpuState.create ()) ppuBus, ppuBus

let private reg (index: int) (value: int) (bus: BusState) =
    Bus.write (Bus.write bus 0x5000us (byte index)) 0x8000us (byte value)

let private windows (bus: BusState) =
    int (snd (Bus.read bus 0x8000us)), int (snd (Bus.read bus 0xFFFFus))

[<Fact>]
let ``電源を入れたとき、最後の 16 KB が $C000 に出る`` () =
    let bus, _ = mkBus ()
    windows bus |> snd |> should equal (prgBanks - 1)

// 外側 $05、内側 $0A。16 KB のバンク番号で数える
[<Theory>]
[<InlineData(0x00, 10, 11)>]
[<InlineData(0x10, 8, 9)>]
[<InlineData(0x20, 12, 13)>]
[<InlineData(0x30, 4, 5)>]
[<InlineData(0x04, 10, 11)>]
[<InlineData(0x08, 10, 10)>]
[<InlineData(0x18, 10, 10)>]
[<InlineData(0x28, 10, 10)>]
[<InlineData(0x38, 10, 10)>]
[<InlineData(0x0C, 10, 11)>]
[<InlineData(0x1C, 10, 11)>]
[<InlineData(0x2C, 10, 11)>]
[<InlineData(0x3C, 10, 11)>]
let ``PRG のモードと大きさで 16 KB のバンクが決まる`` (mode: int, low: int, high: int) =
    let bus, _ = mkBus ()

    bus
    |> reg 0x81 0x05
    |> reg 0x01 0x0A
    |> reg 0x80 mode
    |> windows
    |> should equal (low, high)

// 外側 $0B、内側 $09。固定でない側だけが内側で動く
[<Theory>]
[<InlineData(0x08, 22, 23)>]
[<InlineData(0x18, 22, 21)>]
[<InlineData(0x28, 22, 17)>]
[<InlineData(0x38, 22, 25)>]
[<InlineData(0x0C, 23, 23)>]
[<InlineData(0x1C, 21, 23)>]
[<InlineData(0x2C, 17, 23)>]
[<InlineData(0x3C, 25, 23)>]
let ``片側が固定のモードは、もう片側だけが内側のバンクで動く`` (mode: int, low: int, high: int) =
    let bus, _ = mkBus ()

    bus
    |> reg 0x81 0x0B
    |> reg 0x01 0x09
    |> reg 0x80 mode
    |> windows
    |> should equal (low, high)

[<Fact>]
let ``$5000 は bit7 と bit0 だけでレジスタを選び、$5000 への書き込みではバンクが動かない`` () =
    let bus, _ = mkBus ()
    let before = windows bus
    let bus = Bus.write bus 0x5FFFus 0xFFuy
    windows bus |> should equal before
    Bus.write bus 0xFFFFus 0x02uy |> windows |> should equal (4, 5)

[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
let ``ミラーが 1 画面のとき、$00 と $01 の bit4 で画面が入れ替わる`` (register: int) =
    let state = Mapper28.select Mapper28.initial (byte register)
    let upper = Mapper28.write state 0x10uy
    Mapper28.mirrorMode upper |> should equal SingleScreenUpper

    Mapper28.mirrorMode (Mapper28.write upper 0x00uy)
    |> should equal SingleScreenLower

[<Theory>]
[<InlineData(2)>]
[<InlineData(3)>]
let ``縦と横のミラーは、$00 と $01 の bit4 では変わらない`` (mirror: int) =
    let expected = if mirror = 2 then Vertical else Horizontal
    let state = Mapper28.write (Mapper28.select Mapper28.initial 0x80uy) (byte mirror)
    Mapper28.mirrorMode state |> should equal expected

    for register in [ 0x00uy; 0x01uy ] do
        for value in [ 0x00uy; 0x10uy ] do
            Mapper28.write (Mapper28.select state register) value
            |> Mapper28.mirrorMode
            |> should equal expected

[<Fact>]
let ``CHR RAM は 32 KB で、4 つのバンクが別々に残る`` () =
    let bus, ppuBus = mkBus ()

    let bus =
        (bus, [ 0..3 ])
        ||> List.fold (fun b bank ->
            let b = reg 0x00 bank b
            ppuBus.Write(0x1FFFus, byte (0x40 + bank))
            b)

    [ 0..3 ]
    |> List.map (fun bank ->
        reg 0x00 bank bus |> ignore
        int (ppuBus.Read 0x1FFFus))
    |> should equal [ 0x40; 0x41; 0x42; 0x43 ]

[<Fact>]
let ``読み込んだ機械の CHR RAM も 32 KB になる`` () =
    let machine = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    let ppuBus = NesMachine.ppuBus machine
    NesMachine.write machine 0x5000us 0x00uy
    ppuBus.Write(0x0000us, 0x11uy)
    NesMachine.write machine 0x8000us 0x03uy
    ppuBus.Write(0x0000us, 0x33uy)
    NesMachine.write machine 0x8000us 0x00uy
    ppuBus.Read 0x0000us |> should equal 0x11uy

[<Fact>]
let ``WRAM は無い`` () =
    Mapper.prgRamEnabled (Action53 Mapper28.initial) |> should equal false

[<Fact>]
let ``PRG の早見表は cpuRead と同じバンクを指す`` () =
    for mode in 0..0x3F do
        let state =
            Action53
                { Select = 0
                  ChrBank = 0
                  Inner = 0x0D
                  Mode = mode
                  Outer = 0x06 }

        let map = Mapper.prgMap state cart

        for window in 0..3 do
            int (Mapper.cpuRead state cart (uint16 (0x8000 + window * 0x2000)))
            |> should equal (map.[window] / 0x4000)
