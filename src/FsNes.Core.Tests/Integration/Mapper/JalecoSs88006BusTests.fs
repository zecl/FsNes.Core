module FsNes.Core.Tests.Integration.Mapper.JalecoSs88006BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkJalecoCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x2000) // 256KB

    for b in 0..31 do
        prg.[b * 0x2000] <- byte b

    { Header =
        { Mapper = 18
          PrgBanks = 16
          ChrBanks = 16
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (128 * 0x400)
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkJalecoBus () =
    let cart = mkJalecoCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

[<Fact>]
let ``Mapper.create(18) は Jaleco case を返す`` () =
    match Mapper.create (mkJalecoCart ()) with
    | Some(Jaleco _) -> ()
    | other -> failwithf "expected Jaleco, got %A" other

[<Fact>]
let ``Bus(Jaleco): $8000/$8001 nibble PRG select が Bus.read($8000)へ反映・$E000 は固定最終`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0x8000us 0x0Auy // 低 nibble
    let bus2 = Bus.write bus1 0x8001us 0x01uy // 上位 nibble → bank=0x1A
    let _, v8 = Bus.read bus2 0x8000us
    let _, vE = Bus.read bus2 0xE000us
    v8 |> should equal 26uy
    vE |> should equal 31uy

[<Fact>]
let ``Bus(Jaleco): reload+$F001 enable→CPU tick で down-counter が 0 到達し IRQ 発火（実配線）`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0xE000us 0x03uy // reload nibble0=3 → reload=3
    let bus2 = Bus.write bus1 0xF000us 0x00uy // $F000: counter := reload(3) + ack
    let bus3 = Bus.write bus2 0xF001us 0x01uy // enable + 幅=16bit + ack
    Bus.irqVisible bus3 |> should equal false
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true

[<Fact>]
let ``Bus(Jaleco): enable しなければ IRQ は立たない（対照）`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0xE000us 0x03uy
    let bus2 = Bus.write bus1 0xF000us 0x00uy
    let bus3 = Bus.endCpuStep bus2 200
    Bus.irqVisible bus3 |> should equal false

[<Fact>]
let ``Bus(Jaleco): $F001 再書込で IRQ ラインが下りる（ack）`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0xE000us 0x02uy // reload=2
    let bus2 = Bus.write bus1 0xF000us 0x00uy // counter=2
    let bus3 = Bus.write bus2 0xF001us 0x01uy // enable
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true
    let bus5 = Bus.write bus4 0xF001us 0x01uy // 再書込 → ack
    Bus.irqVisible bus5 |> should equal false

[<Fact>]
let ``Bus(Jaleco): reload=R は R+1 tick 目の wrap で発火（実配線）`` () =
    // endCpuStep n が進めるのは n - BusAccessCount。準備の 4 回の書き込みが 4 を使う
    let setup () =
        let b0 = mkJalecoBus ()
        let b1 = Bus.write b0 0xE000us 0x05uy
        let b2 = Bus.write b1 0xE001us 0x00uy
        let b3 = Bus.write b2 0xF000us 0x00uy
        Bus.write b3 0xF001us 0x01uy

    Bus.irqVisible (Bus.endCpuStep (setup ()) 9) |> should equal false
    Bus.irqVisible (Bus.endCpuStep (setup ()) 10) |> should equal true

[<Fact>]
let ``Bus(Jaleco): reload=0 は最初の tick の wrap で発火（実配線）`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0xE000us 0x00uy
    let bus2 = Bus.write bus1 0xF000us 0x00uy
    let bus3 = Bus.write bus2 0xF001us 0x01uy
    Bus.irqVisible (Bus.endCpuStep bus3 4) |> should equal true

[<Fact>]
let ``Bus(Jaleco): $6000-$7FFF は通常 work RAM＝書いた値が読める（Bandai と逆）`` () =
    let bus0 = mkJalecoBus ()
    let bus1 = Bus.write bus0 0x6000us 0x5Auy
    let _, v = Bus.read bus1 0x6000us
    v |> should equal 0x5Auy
