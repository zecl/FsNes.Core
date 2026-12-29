module FsNes.Core.Tests.Integration.Mapper.Namco163BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Emulator

let private mkN163Cart () =
    let prg = Array.init (256 * 1024) (fun i -> byte (i / 0x2000)) // 各 8KB バンク=番号

    { Header =
        { Mapper = 19
          PrgBanks = (256 * 1024) / (16 * 1024)
          ChrBanks = (256 * 1024) / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.init (256 * 1024) (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 8192 }

let private mkNromCart () =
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

[<Fact>]
let ``Mapper.create(19) は Namco163 case を返す`` () =
    match Mapper.create (mkN163Cart ()) with
    | Some(Namco163 _) -> ()
    | other -> failwithf "expected Namco163, got %A" other

[<Fact>]
let ``Bus(Namco163): $C000 NT select が PpuBus NT source に反映（CHR-ROM-as-NT）`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0xC000us 5uy
    let bus2 = Bus.write bus1 0xC800us 9uy
    ppuBus.Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]
    ppuBus.Read(0x2400us) |> should equal cart.ChrRom.[9 * 0x400]
    ppuBus.Write(0x2000us, 0xFFuy)
    ppuBus.Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]

[<Fact>]
let ``Bus(Namco163): $C000 に $E0-$FF で内蔵 CIRAM（書込可・偶数が bank0・奇数が bank1）`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0xC000us 0xE0uy
    let bus2 = Bus.write bus1 0xC800us 0xE1uy
    ppuBus.Write(0x2000us, 0x33uy)
    ppuBus.Write(0x2400us, 0x44uy)
    ppuBus.Read(0x2000us) |> should equal 0x33uy
    ppuBus.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``Bus(NROM): NT source は無効（$2000 は VRAM 直行・書込可）`` () =
    let cart = mkNromCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let _ = Bus.create cart mapper ppu ppuBus
    ppuBus.Write(0x2000us, 0x77uy)
    ppuBus.Read(0x2000us) |> should equal 0x77uy

[<Fact>]
let ``Bus(Namco163): $5000/$5800 で 15bit IRQ 設定→CPU tick で $7FFF 発火`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    // counter=0x7FFD + enable(bit7)
    let bus1 = Bus.write bus0 0x5000us 0xFDuy
    let bus2 = Bus.write bus1 0x5800us 0xFFuy
    Bus.irqVisible bus2 |> should equal false
    let bus3 = Bus.endCpuStep bus2 8
    Bus.irqVisible bus3 |> should equal true

[<Fact>]
let ``Bus(Namco163): enable しなければ IRQ は立たない（対照）`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0x5000us 0xFDuy
    let bus2 = Bus.write bus1 0x5800us 0x7Fuy // enable(bit7)=0
    let bus3 = Bus.endCpuStep bus2 64
    Bus.irqVisible bus3 |> should equal false

[<Fact>]
let ``Bus(Namco163): $5000 write は pending を ack`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0x5000us 0xFEuy
    let bus2 = Bus.write bus1 0x5800us 0xFFuy
    let bus3 = Bus.endCpuStep bus2 8
    Bus.irqVisible bus3 |> should equal true
    let bus4 = Bus.write bus3 0x5000us 0x00uy
    Bus.irqVisible bus4 |> should equal false

[<Fact>]
let ``Bus(Namco163): $5000/$5800 read が counter 値を返す（副作用なし）`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0x5000us 0x34uy
    let bus2 = Bus.write bus1 0x5800us 0x40uy // 上位=0x40・enable=0（counter は進まない）
    let _, lo = Bus.read bus2 0x5000us
    let _, hi = Bus.read bus2 0x5800us
    lo |> should equal 0x34uy
    hi |> should equal 0x40uy

[<Fact>]
let ``Bus(NROM): $5000/$5800 write は no-op`` () =
    let cart = mkNromCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0x5000us 0xFFuy
    let bus2 = Bus.write bus1 0x5800us 0xFFuy
    let bus3 = Bus.endCpuStep bus2 64
    Bus.irqVisible bus3 |> should equal false
    bus3.DataBus <- 0x50uy
    let _, v = Bus.read bus3 0x5000us
    v |> should equal 0x50uy // open bus

[<Fact>]
let ``Bus(Namco163): $F800 addr + $4800 data で sound RAM に書ける（auto-inc）`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    // addr $00 + auto-inc(bit7)
    let bus1 = Bus.write bus0 0xF800us 0x80uy
    let bus2 = Bus.write bus1 0x4800us 0x11uy
    let bus3 = Bus.write bus2 0x4800us 0x22uy
    let bus4 = Bus.write bus3 0xF800us 0x80uy
    let bus5, v0 = Bus.read bus4 0x4800us
    let _, v1 = Bus.read bus5 0x4800us
    v0 |> should equal 0x11uy
    v1 |> should equal 0x22uy

[<Fact>]
let ``Bus(Namco163): $E000 の bit6（消音）を立てても下ろしても、PRG バンクは下位で決まり例外が出ない`` () =
    let cart = mkN163Cart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0xE000us 0x43uy // bit6=1(sound disable) + bank=3
    Bus.read bus1 0x8000us |> snd |> should equal 3uy

    match Bus.write bus1 0xE000us 0x03uy with // bit6=0（enable）
    | _ -> () // 例外が出ないことだけを見る

[<Fact>]
let ``Bus(NROM): $4800/$F800 は no-op`` () =
    let cart = mkNromCart ()
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus0 = Bus.create cart mapper ppu ppuBus
    let bus1 = Bus.write bus0 0x4800us 0xFFuy
    bus1.DataBus <- 0x48uy
    let _, v = Bus.read bus1 0x4800us
    v |> should equal 0x48uy // open bus

[<Fact>]
let ``SaveState(Namco163): applyDto が NT source を再 push（save-anywhere 復元）`` () =
    let cart = mkN163Cart ()

    let m1 =
        NesMachine.fromCartridge
            cart
            (Namco163(
                { Chr = Array.zeroCreate 8
                  Nt = [| 5uy; 0uy; 0uy; 0uy |]
                  Prg = Array.zeroCreate 3 },
                Namco163Irq(),
                Namco163Audio()
            ))

    (NesMachine.ppuBus m1).Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]

    let dto = SaveState.toDto m1

    let m2 = NesMachine.fromCartridge cart (Mapper.create cart |> Option.get)
    (NesMachine.ppuBus m2).Read(0x2000us) |> should equal cart.ChrRom.[0] // 復元前は bank0

    match SaveState.applyDto m2 dto with
    | Ok m3 -> (NesMachine.ppuBus m3).Read(0x2000us) |> should equal cart.ChrRom.[5 * 0x400]
    | Error e -> failwithf "applyDto failed: %s" e

[<Fact>]
let ``まとめて進めたときの音量は、カセットの種類ごとの大きさになる`` () =
    let peak (submapper: int option) =
        let cart = mkN163Cart ()

        let cart =
            { cart with
                Header =
                    { cart.Header with
                        Submapper = submapper } }

        let make () =
            let audio = Namco163Audio()
            let ram = Array.zeroCreate<byte> 128
            ram.[0x7F] <- 0x0Fuy

            audio.Restore
                { audio.FullSnapshot() with
                    SoundRam = ram }

            Namco163(Namco163.initial, Namco163Irq(), audio)

        let one, many = make (), make ()
        Mapper.advanceExpansionAudio one 20
        let marks = [| 20 |]
        Mapper.advanceThroughSamples many cart 20 marks 0 1
        marks.[0] |> should equal (Mapper.expansionLevel one cart)
        marks.[0]

    [ None; Some 1; Some 2; Some 3; Some 4; Some 5 ]
    |> List.map peak
    |> should equal (List.map (fun v -> -120 * v) [ 575; 0; 0; 264; 444; 575 ])
