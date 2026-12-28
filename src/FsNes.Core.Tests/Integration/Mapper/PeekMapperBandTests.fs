module FsNes.Core.Tests.Integration.Mapper.PeekMapperBandTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

// Bus.peek の $4800-$5FFF。副作用なしに値を作れる番地は read と同じ値を返し、作れない番地は 0 を返す。

let private mkN163Cart () =
    { Header =
        { Mapper = 19
          PrgBanks = (256 * 1024) / (16 * 1024)
          ChrBanks = (256 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (256 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (256 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkMmc5Cart () =
    { Header =
        { Mapper = 5
          PrgBanks = (128 * 1024) / (16 * 1024)
          ChrBanks = (256 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (256 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF))
      PrgRam = Array.zeroCreate<byte> (64 * 1024) }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

let private writeAll bus (regs: (int * int) list) =
    (bus, regs) ||> List.fold (fun b (a, v) -> Bus.write b (uint16 a) (byte v))

// $4800 は読むと番地が自動で進むので、peek は 0 を返す
[<Fact>]
let ``peek $4800 を 3 回呼んでも N163 の sound RAM ポインタは進まない`` () =
    let cart = mkN163Cart ()
    let bus0, _ = mkBus cart

    // addr $00 + auto-inc(bit7)
    let bus1 = Bus.write bus0 0xF800us 0x80uy
    let bus2 = Bus.write bus1 0x4800us 0x11uy
    let bus3 = Bus.write bus2 0x4800us 0x22uy
    let bus4 = Bus.write bus3 0xF800us 0x80uy

    Bus.peek bus4 0x4800us |> should equal 0uy
    Bus.peek bus4 0x4800us |> should equal 0uy
    Bus.peek bus4 0x4800us |> should equal 0uy

    // read が最初のバイトから始まる
    let bus5, v0 = Bus.read bus4 0x4800us
    let _, v1 = Bus.read bus5 0x4800us
    v0 |> should equal 0x11uy
    v1 |> should equal 0x22uy

[<Fact>]
let ``peek $5204 を呼んでも MMC5 の IRQ pending は変わらない（read なら消える）`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = writeAll bus0 [ 0x5203, 10; 0x5204, 0x80 ]
    ppuBus.NotifyScanline 10
    Mapper.mmc5IrqPending bus1.Mapper |> should equal true

    Bus.peek bus1 0x5204us |> ignore
    Bus.peek bus1 0x5204us |> ignore
    Bus.peek bus1 0x5204us |> ignore

    Mapper.mmc5IrqPending bus1.Mapper |> should equal true
    Bus.read bus1 0x5204us |> ignore
    Mapper.mmc5IrqPending bus1.Mapper |> should equal false

// read と同じかだけでなく絶対値も見る。両方が同じように壊れても分かるようにするため

[<Fact>]
let ``peek $5205 $5206 は MMC5 の乗算結果を返す`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart
    let bus1 = writeAll bus0 [ 0x5205, 0x12; 0x5206, 0x10 ] // 0x12 * 0x10 = 0x0120

    Bus.peek bus1 0x5205us |> should equal 0x20uy // 積下位
    Bus.peek bus1 0x5206us |> should equal 0x01uy // 積上位

    Bus.peek bus1 0x5205us |> should equal (Bus.read bus1 0x5205us |> snd)
    Bus.peek bus1 0x5206us |> should equal (Bus.read bus1 0x5206us |> snd)

[<Fact>]
let ``peek $5C00 は ExRAM の中身を返す（mode2）`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart
    let bus1 = writeAll bus0 [ 0x5104, 2 ] // ExRAM mode2（RAM writable）
    let bus2 = Bus.write bus1 0x5C05us 0x99uy

    Bus.peek bus2 0x5C05us |> should equal 0x99uy

[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
let ``peek $5C00 は mode0 1 では 0xFF を返す（open bus 近似）`` (mode: int) =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart
    let bus1 = writeAll bus0 [ 0x5104, mode ]

    Bus.peek bus1 0x5C00us |> should equal 0xFFuy
    Bus.peek bus1 0x5FFFus |> should equal 0xFFuy

[<Fact>]
let ``peek $5000 $5800 は N163 の IRQ counter を返す`` () =
    let cart = mkN163Cart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0x5000us 0x34uy
    let bus2 = Bus.write bus1 0x5800us 0x40uy // 上位=0x40・enable=0（counter は進まない）

    Bus.peek bus2 0x5000us |> should equal 0x34uy
    Bus.peek bus2 0x5800us |> should equal 0x40uy

[<Fact>]
let ``peek $5204 は MMC5 の status を返す（値は read と同じ・ack だけしない）`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = writeAll bus0 [ 0x5203, 10; 0x5204, 0x80 ]
    ppuBus.NotifyScanline 10

    // bit7=pending。bit6（in-frame）は scanline 0 で rendering off なので 0
    Bus.peek bus1 0x5204us |> should equal 0x80uy

    // read は pending を消すので peek を先に読む。read は PPU を進めてから、peek は進めずに読むので、
    // scanline や rendering の境目では bit6 だけ食い違う。それは仕様なので、peek に tick を足さない。
    let peeked = Bus.peek bus1 0x5204us
    let readValue = Bus.read bus1 0x5204us |> snd
    peeked |> should equal readValue

[<Fact>]
let ``peek $5000-$5FFF は非対応マッパーでは 0`` () =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (2 * 0x4000)
          ChrRom = Array.init 0x2000 (fun i -> byte (i &&& 0xFF))
          PrgRam = Array.zeroCreate<byte> 8192 }

    let bus0, _ = mkBus cart
    Bus.peek bus0 0x5000us |> should equal 0uy
    Bus.peek bus0 0x5204us |> should equal 0uy
    Bus.peek bus0 0x5C00us |> should equal 0uy
    Bus.peek bus0 0x5000us |> should equal (Bus.read bus0 0x5000us |> snd)
