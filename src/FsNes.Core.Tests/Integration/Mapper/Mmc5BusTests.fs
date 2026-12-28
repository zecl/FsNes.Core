module FsNes.Core.Tests.Integration.Mapper.Mmc5BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkMmc5Cart () =
    { Header =
        { Mapper = 5
          PrgBanks = (128 * 1024) / (16 * 1024)
          ChrBanks = (256 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号
      ChrRom = Array.init (256 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> (64 * 1024) } // 64KB

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

let private writeAll bus (regs: (int * int) list) =
    (bus, regs) ||> List.fold (fun b (a, v) -> Bus.write b (uint16 a) (byte v))

[<Fact>]
let ``Mapper.create(5) は Mmc5 case を返す`` () =
    match Mapper.create (mkMmc5Cart ()) with
    | Some(Mmc5 _) -> ()
    | other -> failwithf "expected Mmc5, got %A" other

[<Fact>]
let ``Bus(MMC5): $5101+$5120-$5127 の CHR banking が PpuBus fetch に反映`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart

    // CHR mode 3(1K)、$5120-$5127 = bank 1-8
    let regs = (0x5101, 3) :: [ for i in 0..7 -> (0x5120 + i, i + 1) ]
    writeAll bus0 regs |> ignore

    ppuBus.Read(0x0000us) |> should equal cart.ChrRom.[1 * 0x400]
    ppuBus.Read(0x0400us) |> should equal cart.ChrRom.[2 * 0x400]
    ppuBus.Read(0x1C00us) |> should equal cart.ChrRom.[8 * 0x400]

[<Fact>]
let ``Bus(MMC5): $5105 で全 slot fill・$5106/$5107 が fill tile/attr に反映`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart

    writeAll bus0 [ 0x5106, 0x2A; 0x5107, 0x01; 0x5105, 0xFF ] |> ignore

    ppuBus.Read(0x2000us) |> should equal 0x2Auy // タイル
    ppuBus.Read(0x23C0us) |> should equal 0x55uy // 属性（attr 1 * 0x55）

[<Fact>]
let ``Bus(MMC5): $5105 で CIRAM slot は書込可・ExRAM slot は 0`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart

    // 0x18 = 0b00_01_10_00。slot0=CIRAM0 / slot1=ExRAM / slot2=CIRAM1 / slot3=CIRAM0
    writeAll bus0 [ 0x5105, 0x18 ] |> ignore
    ppuBus.Write(0x2000us, 0x42uy)
    ppuBus.Read(0x2000us) |> should equal 0x42uy
    ppuBus.Read(0x2400us) |> should equal 0uy

[<Fact>]
let ``Bus(MMC5): $5100+$5114-$5117 の PRG banking が $8000+ read に反映`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    // PRG mode 3(8K×4)。bit7=ROM
    let bus1 =
        writeAll bus0 [ 0x5100, 3; 0x5114, 0x83; 0x5115, 0x84; 0x5116, 0x85; 0x5117, 0x86 ]

    Bus.read bus1 0x8000us |> snd |> should equal 3uy
    Bus.read bus1 0xA000us |> snd |> should equal 4uy
    Bus.read bus1 0xC000us |> snd |> should equal 5uy
    Bus.read bus1 0xE000us |> snd |> should equal 6uy

[<Fact>]
let ``Bus(MMC5): $5113 banked PrgRam・$5102/$5103 protect gating`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    // $5102=2 と $5103=1 で write protect を解除、$5113=bank2
    let bus1 = writeAll bus0 [ 0x5102, 2; 0x5103, 1; 0x5113, 2 ]
    let bus2 = Bus.write bus1 0x6000us 0xABuy
    Bus.read bus2 0x6000us |> snd |> should equal 0xABuy
    cart.PrgRam.[2 * 0x2000] |> should equal 0xABuy

[<Fact>]
let ``Bus(MMC5): protect 未解除では PrgRam write 無視`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    let bus1 = writeAll bus0 [ 0x5113, 0 ]
    let bus2 = Bus.write bus1 0x6000us 0xCDuy
    Bus.read bus2 0x6000us |> snd |> should equal 0uy

[<Fact>]
let ``Bus(MMC5): $5114 bit7=0 の $8000 窓は RAM・write が PrgRam へ`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    // $5102/$5103 で protect 解除、$5100=3 は 8K×4、$5114 は bit7=0 で RAM bank0
    let bus1 = writeAll bus0 [ 0x5102, 2; 0x5103, 1; 0x5100, 3; 0x5114, 0x00 ]
    let bus2 = Bus.write bus1 0x8000us 0x77uy
    Bus.read bus2 0x8000us |> snd |> should equal 0x77uy
    cart.PrgRam.[0] |> should equal 0x77uy

[<Fact>]
let ``Bus(MMC5): $5205/$5206 乗算器（write 入力→read 積）`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    let bus1 = writeAll bus0 [ 0x5205, 0x12; 0x5206, 0x10 ]
    Bus.read bus1 0x5205us |> snd |> should equal 0x20uy // 積下位
    Bus.read bus1 0x5206us |> snd |> should equal 0x01uy // 積上位

[<Fact>]
let ``Bus(MMC5): $5104=2 で ExRAM($5C00-$5FFF)が r/w 可`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    let bus1 = writeAll bus0 [ 0x5104, 2 ]
    let bus2 = Bus.write bus1 0x5C05us 0x99uy
    Bus.read bus2 0x5C05us |> snd |> should equal 0x99uy

[<Fact>]
let ``Bus(MMC5): $5104=3 は ExRAM read-only（write 無視・read 可）`` () =
    let cart = mkMmc5Cart ()
    let bus0, _ = mkBus cart

    let bus1 = writeAll bus0 [ 0x5104, 2 ]
    let bus2 = Bus.write bus1 0x5C05us 0x55uy
    let bus3 = writeAll bus2 [ 0x5104, 3 ]
    let bus4 = Bus.write bus3 0x5C05us 0xFFuy
    Bus.read bus4 0x5C05us |> snd |> should equal 0x55uy

[<Fact>]
let ``Bus(MMC5): $5203+$5204 設定→compare scanline の NotifyScanline だけで IRQ pending`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = writeAll bus0 [ 0x5203, 50; 0x5204, 0x80 ]

    ppuBus.NotifyScanline 49
    Mapper.mmc5IrqPending bus1.Mapper |> should equal false
    ppuBus.NotifyScanline 50
    Mapper.mmc5IrqPending bus1.Mapper |> should equal true
    Bus.irqVisible bus1 |> should equal true

[<Fact>]
let ``Bus(MMC5): $5204 read が bit7 pending を返し ack で pending クリア`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = writeAll bus0 [ 0x5203, 10; 0x5204, 0x80 ]
    ppuBus.NotifyScanline 10

    // bit6（in-frame）は、rendering off なので 0
    let v = Bus.read bus1 0x5204us |> snd
    v &&& 0x80uy |> should equal 0x80uy
    Mapper.mmc5IrqPending bus1.Mapper |> should equal false

[<Fact>]
let ``Bus(MMC5): disable 中は compare 一致でも発火しない`` () =
    let cart = mkMmc5Cart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = writeAll bus0 [ 0x5203, 20; 0x5204, 0x00 ]
    ppuBus.NotifyScanline 20
    Mapper.mmc5IrqPending bus1.Mapper |> should equal false

[<Fact>]
let ``Bus(非MMC5=NROM): NotifyScanline は何もせず IRQ も立てない`` () =
    let nrom =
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

    let bus0, ppuBus = mkBus nrom

    for s in 0..239 do
        ppuBus.NotifyScanline s

    Mapper.mmc5IrqPending bus0.Mapper |> should equal false
    Bus.irqVisible bus0 |> should equal false

let private chrRegs =
    (0x5101, 3) :: [ for i in 0..7 -> 0x5120 + i, 0x10 + i ]
    @ [ for i in 0..3 -> 0x5128 + i, 0x20 + i ]

/// スプライト・背景・$2007 が読む、$0000 と $1000 のバンク
let private chrSeen (ppuBus: PpuBus) =
    [ for a in [ 0x0000us; 0x1000us ] -> ppuBus.Read a, ppuBus.ReadBgPattern a, ppuBus.ReadData a ]

[<Fact>]
let ``Bus(MMC5): 8x8 は背景も $2007 も $5120-$5127`` () =
    let bus, ppuBus = mkBus (mkMmc5Cart ())
    writeAll bus chrRegs |> ignore

    chrSeen ppuBus
    |> should equal [ 0x10uy, 0x10uy, 0x10uy; 0x14uy, 0x14uy, 0x14uy ]

[<Fact>]
let ``Bus(MMC5): 8x16 は背景が $5128-$512B、$2007 は最後に書いた組`` () =
    let bus0, ppuBus = mkBus (mkMmc5Cart ())
    let bus1 = writeAll bus0 ((0x2000, 0x20) :: chrRegs)

    chrSeen ppuBus
    |> should equal [ 0x10uy, 0x20uy, 0x20uy; 0x14uy, 0x20uy, 0x20uy ]

    let bus2 = writeAll bus1 [ 0x5120, 0x18 ]

    chrSeen ppuBus
    |> should equal [ 0x18uy, 0x20uy, 0x18uy; 0x14uy, 0x20uy, 0x14uy ]

    let bus3 = writeAll bus2 [ 0x5128, 0x28 ]

    chrSeen ppuBus
    |> should equal [ 0x18uy, 0x28uy, 0x28uy; 0x14uy, 0x28uy, 0x28uy ]

    writeAll bus3 [ 0x2000, 0x00; 0x2000, 0x20 ] |> ignore

    chrSeen ppuBus
    |> should equal [ 0x18uy, 0x28uy, 0x18uy; 0x14uy, 0x28uy, 0x14uy ]

let private mmc5Image (flags7: byte) (byte10: byte) =
    Array.append
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           1uy
           1uy
           0x50uy
           flags7
           0uy
           0uy
           byte10
           0uy
           0uy
           0uy
           0uy
           0uy |]
        (Array.zeroCreate (0x4000 + 0x2000))

let private parseMmc5 (image: byte[]) =
    match INes.parse image with
    | Ok cart -> cart
    | Error e -> failwithf "%A" e

let private ramAt (bus: BusState) (bank: int) (value: byte) =
    let bus = writeAll bus [ 0x5102, 2; 0x5103, 1; 0x5113, bank ]
    Bus.write bus 0x6000us value

[<Theory>]
[<InlineData(0x00uy, 0x08uy, 0)>]
[<InlineData(0x07uy, 0x08uy, 0x2000)>]
[<InlineData(0x0Auy, 0x08uy, 0x10000)>]
[<InlineData(0x0Euy, 0x08uy, 0x100000)>]
[<InlineData(0x77uy, 0x08uy, 0x4000)>]
[<InlineData(0x00uy, 0x00uy, 0x10000)>]
let ``MMC5 の PRG RAM は NES 2.0 なら宣言どおり、iNES 1 なら 64K`` (byte10: byte, flags7: byte, size: int) =
    (parseMmc5 (mmc5Image flags7 byte10)).PrgRam.Length |> should equal size

[<Fact>]
let ``Bus(5): 8K の PRG RAM では $5113 のどの値も同じバンクに当たる`` () =
    let bus, _ = mkBus (parseMmc5 (mmc5Image 0x08uy 0x07uy))
    let bus = ramAt bus 0 0x11uy
    let bus = ramAt bus 5 0x22uy
    let bus = writeAll bus [ 0x5113, 0 ]
    snd (Bus.read bus 0x6000us) |> should equal 0x22uy

[<Fact>]
let ``Bus(5): 1MB の PRG RAM では $5113 の 7 ビットで 128 バンクを分けて選べる`` () =
    let bus, _ = mkBus (parseMmc5 (mmc5Image 0x08uy 0x0Euy))
    let bus = ramAt bus 0 0x11uy
    let bus = ramAt bus 0x48 0x22uy
    let bus = writeAll bus [ 0x5113, 0 ]
    snd (Bus.read bus 0x6000us) |> should equal 0x11uy
    let bus = writeAll bus [ 0x5113, 0x48 ]
    snd (Bus.read bus 0x6000us) |> should equal 0x22uy

[<Fact>]
let ``Bus(5): PRG RAM を持たない NES 2.0 では RAM の窓がバスの値を返し、$6000 を読み書きしても落ちない`` () =
    let bus, _ = mkBus (parseMmc5 (mmc5Image 0x08uy 0x00uy))
    let bus = ramAt bus 0 0x5Auy
    let bus = writeAll bus [ 0x5100, 3; 0x5114, 0x00 ]
    let bus = Bus.write bus 0x8000us 0x3Cuy
    snd (Bus.read bus 0x8000us) |> should equal 0x3Cuy
    Bus.read bus 0x6000us |> ignore
    Bus.peek bus 0x6000us |> ignore
