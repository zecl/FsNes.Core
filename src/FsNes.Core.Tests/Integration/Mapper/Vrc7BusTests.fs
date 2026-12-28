module FsNes.Core.Tests.Integration.Mapper.Vrc7BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

/// 各 8KB PRG バンク先頭に bank 番号を書いた VRC7 カート（128KB）。
let private mkVrc7Cart () =
    let prg = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        prg.[b * 0x2000] <- byte b

    { Header =
        { Mapper = 85
          PrgBanks = 8
          ChrBanks = 0
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkVrc7Bus () =
    let cart = mkVrc7Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Bus(VRC7): create 85 が Vrc7 を生成する`` () =
    match (mkVrc7Bus ()).Mapper with
    | Vrc7 _ -> ()
    | other -> failwithf "expected Vrc7, got %A" other

[<Fact>]
let ``Bus(VRC7): PRG banking が write→read で切替わる（$8000/$8010/$9000）`` () =
    let bus0 = mkVrc7Bus ()
    let bus1 = Bus.write bus0 0x8000us 3uy
    let bus2 = Bus.write bus1 0x8010us 5uy // A4 で $A000 の窓
    let bus3 = Bus.write bus2 0x9000us 9uy // $C000 の窓
    let _, v8 = Bus.read bus3 0x8000us
    let _, vA = Bus.read bus3 0xA000us
    let _, vC = Bus.read bus3 0xC000us
    let _, vE = Bus.read bus3 0xE000us
    v8 |> should equal 3uy
    vA |> should equal 5uy
    vC |> should equal 9uy
    vE |> should equal 15uy // 固定 最終

[<Fact>]
let ``Bus(VRC7): latch+control enable→CPU tick で IRQ 発火→irqVisible`` () =
    let bus0 = mkVrc7Bus ()
    // latch=0xF0 は cycle mode で 16 tick で overflow
    let bus1 = Bus.write bus0 0xE010us 0xF0uy
    let bus2 = Bus.write bus1 0xF000us 0x06uy // M=1(cycle) / E=1
    Bus.irqVisible bus2 |> should equal false
    let bus3 = Bus.endCpuStep bus2 32
    Bus.irqVisible bus3 |> should equal true

[<Fact>]
let ``Bus(VRC7): enable しなければ IRQ は立たない（対照）`` () =
    let bus0 = mkVrc7Bus ()
    let bus1 = Bus.write bus0 0xE010us 0xF0uy
    let bus2 = Bus.endCpuStep bus1 200
    Bus.irqVisible bus2 |> should equal false

[<Fact>]
let ``Bus(VRC7): ack($F010)で IRQ ラインが下りる`` () =
    let bus0 = mkVrc7Bus ()
    let bus1 = Bus.write bus0 0xE010us 0xF0uy
    let bus2 = Bus.write bus1 0xF000us 0x06uy // M=1 / E=1
    let bus3 = Bus.endCpuStep bus2 32
    Bus.irqVisible bus3 |> should equal true
    let bus4 = Bus.write bus3 0xF010us 0x00uy
    Bus.irqVisible bus4 |> should equal false

[<Fact>]
let ``Bus(VRC7): $E000 bit7 で $6000-$7FFF work RAM が enable→往復する`` () =
    let bus0 = mkVrc7Bus ()
    let bus1 = Bus.write bus0 0xE000us 0x80uy // S=1（WRAM enable）
    let bus2 = Bus.write bus1 0x6000us 0x5Auy
    let bus3 = Bus.write bus2 0x7FFFus 0xA5uy
    let bus4, v0 = Bus.read bus3 0x6000us
    let _, v1 = Bus.read bus4 0x7FFFus
    v0 |> should equal 0x5Auy
    v1 |> should equal 0xA5uy

/// 音の波が 0 を横切る瞬間に当たらないよう、刻んで見た中の最大の expansion level を返す。
/// endCpuStep が進めるのは引数から BusAccessCount を引いた分なので、それより十分大きく刻む。
let private maxExpLevel (bus0: BusState) (chunks: int) =
    let mutable bus = bus0
    let mutable mx = 0

    for _ in 1..chunks do
        bus <- Bus.endCpuStep bus 300
        bus.Settle()
        mx <- max mx (Mapper.expansionLevel bus.Mapper bus.Cartridge)

    mx

[<Fact>]
let ``Bus(VRC7): $9010 select→$9030 data で OPLL に key-on→expansion level≠0`` () =
    let bus0 = mkVrc7Bus ()
    // ch0 inst1 vol0 / fnum / key-on
    let w reg value bus =
        let b1 = Bus.write bus 0x9010us (byte reg)
        Bus.write b1 0x9030us (byte value)

    let bus1 =
        bus0
        |> w 0x30 (1 <<< 4)
        |> w 0x10 0x55
        |> w 0x20 (0x10 ||| (0x4 <<< 1) ||| 0x01)

    maxExpLevel bus1 60 |> should be (greaterThan 0)

[<Fact>]
let ``Bus(VRC7): key-on 無しは expansion level 0（対照）`` () =
    let bus0 = mkVrc7Bus ()

    let w reg value bus =
        let b1 = Bus.write bus 0x9010us (byte reg)
        Bus.write b1 0x9030us (byte value)

    let bus1 = bus0 |> w 0x30 (1 <<< 4) |> w 0x10 0x55 |> w 0x20 ((0x4 <<< 1) ||| 0x01)
    maxExpLevel bus1 60 |> should equal 0

[<Fact>]
let ``Bus(VRC7): $E000 bit6 silence で expansion level が 0 にゲートされる`` () =
    let bus0 = mkVrc7Bus ()

    let w reg value bus =
        let b1 = Bus.write bus 0x9010us (byte reg)
        Bus.write b1 0x9030us (byte value)

    let bus1 =
        bus0
        |> w 0x30 (1 <<< 4)
        |> w 0x10 0x55
        |> w 0x20 (0x10 ||| (0x4 <<< 1) ||| 0x01)

    maxExpLevel bus1 60 |> should be (greaterThan 0)
    let bus2 = Bus.write bus1 0xE000us 0x40uy
    maxExpLevel bus2 10 |> should equal 0
