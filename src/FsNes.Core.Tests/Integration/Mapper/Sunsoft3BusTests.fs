module FsNes.Core.Tests.Integration.Mapper.Sunsoft3BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart () =
    { Header =
        { Mapper = 67
          PrgBanks = (128 * 1024) / (16 * 1024) // 8×16KB=128KB
          ChrBanks = (128 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (128 * 1024) (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号
      ChrRom = Array.init (128 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(67) は Sunsoft3 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Sunsoft3 _) -> ()
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``Bus(Sunsoft3): $F800 PRG select が Bus.read に反映・$C000 は固定最終`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let bus1 = Bus.write bus0 0xF800us 3uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vC = Bus.read bus1 0xC000us
    v8 |> should equal 3uy
    vC |> should equal 7uy

[<Fact>]
let ``Bus(Sunsoft3): power-on 直後の $C000 が最終バンク`` () =
    let cart = mkCart ()
    let bus0, _ = mkBus cart
    let _, vC = Bus.read bus0 0xC000us
    let _, vF = Bus.read bus0 0xFFFFus
    vC |> should equal 7uy
    vF |> should equal 7uy

[<Fact>]
let ``Bus(Sunsoft3): $C800 write-twice + $D800 enable → CPU tick で IRQ 発火`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xC800us 0x00uy // 1 回目 = 上位
    let bus2 = Bus.write bus1 0xC800us 0x05uy // 2 回目 = 下位 → counter=5
    let bus3 = Bus.write bus2 0xD800us 0x10uy // enable(bit4)
    Bus.irqVisible bus3 |> should equal false
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true

[<Fact>]
let ``Bus(Sunsoft3): counter=N はちょうど N+1 tick 後に発火（0xFFFF underflow）`` () =
    // endCpuStep n が進めるのは n - BusAccessCount。準備の 3 回の書き込みが 3 を使う。
    // counter=5 は 5→4→3→2→1→0→0xFFFF で、6 tick 目に発火する
    let setup () =
        let b0, _ = mkBus (mkCart ())
        let b1 = Bus.write b0 0xC800us 0x00uy
        let b2 = Bus.write b1 0xC800us 0x05uy // counter=5
        Bus.write b2 0xD800us 0x10uy // enable

    Bus.irqVisible (Bus.endCpuStep (setup ()) 8) |> should equal false // 5 tick
    Bus.irqVisible (Bus.endCpuStep (setup ()) 9) |> should equal true // 6 tick

[<Fact>]
let ``Bus(Sunsoft3): enable しなければ IRQ は立たない（対照）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xC800us 0x00uy
    let bus2 = Bus.write bus1 0xC800us 0x05uy
    let bus3 = Bus.endCpuStep bus2 500
    Bus.irqVisible bus3 |> should equal false

[<Fact>]
let ``Bus(Sunsoft3): $D800 では IRQ ラインは下りず、A11=0 の書き込みで下りる`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xC800us 0x00uy
    let bus2 = Bus.write bus1 0xC800us 0x02uy
    let bus3 = Bus.write bus2 0xD800us 0x10uy
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true
    let bus5 = Bus.write bus4 0xD800us 0x00uy
    Bus.irqVisible bus5 |> should equal true
    let bus6 = Bus.write bus5 0xF000us 0x00uy
    Bus.irqVisible bus6 |> should equal false

[<Fact>]
let ``Bus(Sunsoft3): A11=0 の ack 書き込みは PRG の bank を変えない`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xF800us 3uy
    let bus2 = Bus.write bus1 0xF000us 5uy
    let _, v8 = Bus.read bus2 0x8000us
    v8 |> should equal 3uy

[<Fact>]
let ``Bus(Sunsoft3): 発火は 1 発だけ（自己 disable・回り続けない）`` () =
    let bus0, _ = mkBus (mkCart ())
    let bus1 = Bus.write bus0 0xC800us 0x00uy
    let bus2 = Bus.write bus1 0xC800us 0x02uy
    let bus3 = Bus.write bus2 0xD800us 0x10uy
    let bus4 = Bus.endCpuStep bus3 32
    Bus.irqVisible bus4 |> should equal true
    let bus5 = Bus.write bus4 0xC800us 0x00uy // ack にならない書き込み
    let bus6 = Bus.endCpuStep bus5 2000
    Bus.irqVisible bus6 |> should equal true

[<Fact>]
let ``Bus(Sunsoft3): $E800 のミラー切替が PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0xE800us 0x00uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Read(0x2800us) |> should equal 0x33uy
    let _ = Bus.write bus1 0xE800us 0x01uy
    ppuBus.Write(0x2000us, 0x44uy)
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(Sunsoft3): $E800 の単画面モード（ScreenA/B）が PpuBus に反映される`` () =
    let cart = mkCart ()
    let bus0, ppuBus = mkBus cart
    let bus1 = Bus.write bus0 0xE800us 0x02uy // ScreenA
    ppuBus.Write(0x2000us, 0x55uy)
    ppuBus.Read(0x2400us) |> should equal 0x55uy
    ppuBus.Read(0x2800us) |> should equal 0x55uy
    ppuBus.Read(0x2C00us) |> should equal 0x55uy
    // ScreenB は別の 1KB bank
    let _ = Bus.write bus1 0xE800us 0x03uy
    ppuBus.Write(0x2000us, 0x66uy)
    ppuBus.Read(0x2C00us) |> should equal 0x66uy
