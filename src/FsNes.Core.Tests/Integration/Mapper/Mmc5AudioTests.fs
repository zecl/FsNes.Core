module FsNes.Core.Tests.Integration.Mapper.Mmc5AudioTests

open System.Text
open System.Text.Json.Nodes
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Mapper
open FsNes.Core.Bus
open FsNes.Core.Emulator

// 出典は https://www.nesdev.org/wiki/MMC5_audio

let private QuarterFrame = 7457

let private audio (writes: (int * int) list) =
    let a = Mmc5Audio()

    for addr, value in writes do
        a.Write(addr, byte value)

    a

let private run (cycles: int) (a: Mmc5Audio) : int list =
    [ for _ in 1..cycles do
          a.TickCpuCycle()
          a.Level ]

/// 高低の入れ替わりで測った 1 周の CPU サイクル
let private cyclesPerWave (levels: int list) =
    let ups =
        List.pairwise levels
        |> List.indexed
        |> List.choose (fun (i, (a, b)) -> if a = 0 && b <> 0 then Some i else None)

    List.pairwise ups |> List.map (fun (a, b) -> b - a) |> List.distinct

[<Fact>]
let ``矩形波は APU と逆向きに、APU と同じ大きさで鳴る`` () =
    for first, bit in [ 0x5000, 1; 0x5004, 2 ] do
        let a = audio [ 0x5015, bit; first, 0xBF; first + 2, 100; first + 3, 0 ]
        let levels = run 4000 a
        List.min levels |> should equal (-15 * ExpansionVolume.Mmc5Pulse)
        List.max levels |> should equal 0
        cyclesPerWave levels |> should equal [ 16 * 101 ]

    let both =
        audio
            [ 0x5015, 3
              0x5000, 0xBF
              0x5004, 0xBF
              0x5003, 0
              0x5007, 0
              0x5002, 9
              0x5006, 9 ]

    run 4000 both |> List.min |> should equal (-30 * ExpansionVolume.Mmc5Pulse)

[<Fact>]
let ``矩形波は周期が短くても長くても消えない`` () =
    for period in [ 3; 7; 0x400; 0x7FF ] do
        let a =
            audio
                [ 0x5015, 1
                  0x5000, 0xBF
                  0x5001, 0xFF
                  0x5002, period &&& 0xFF
                  0x5003, period >>> 8 ]

        let levels = run (16 * (period + 1) * 3) a
        (period, cyclesPerWave levels) |> should equal (period, [ 16 * (period + 1) ])

[<Fact>]
let ``レングスとエンベロープは 240 Hz で進む`` () =
    // レングスの表の 3 番は 2
    let length = audio [ 0x5015, 1; 0x5000, 0x9F; 0x5002, 9; 0x5003, 3 <<< 3 ]
    run (QuarterFrame * 2 - 1) length |> ignore
    length.Status |> should equal 1uy
    run 1 length |> ignore
    length.Status |> should equal 0uy

    // エンベロープは周期 0 で、1 回目に 15、そのあと 1 ずつ下がる
    let envelope = audio [ 0x5015, 1; 0x5000, 0xA0; 0x5002, 9; 0x5003, 0 ]
    run QuarterFrame envelope |> ignore

    for volume in [ 15; 14; 13 ] do
        run (QuarterFrame - 1) envelope
        |> List.min
        |> should equal (-volume * ExpansionVolume.Mmc5Pulse)

        run 1 envelope |> ignore

[<Fact>]
let ``$5015 はチャンネルを止め、鳴っているチャンネルを返す`` () =
    let a = audio [ 0x5015, 3; 0x5000, 0xBF; 0x5004, 0xBF; 0x5003, 0; 0x5007, 0 ]
    a.Status |> should equal 3uy
    a.Write(0x5015, 2uy)
    a.Status |> should equal 2uy
    a.Write(0x5015, 0uy)
    a.Status |> should equal 0uy
    run 100 a |> List.distinct |> should equal [ 0 ]

[<Fact>]
let ``PCM は書いた値だけ下がり、0 は音を変えずに IRQ を立てる`` () =
    let a = audio [ 0x5010, 0x80; 0x5011, 200 ]
    a.Level |> should equal (-200 * ExpansionVolume.Mmc5Pcm)
    a.IrqPending |> should equal false

    a.Write(0x5011, 0uy)
    a.Level |> should equal (-200 * ExpansionVolume.Mmc5Pcm)
    a.IrqPending |> should equal true

    a.Write(0x5011, 1uy)
    a.IrqPending |> should equal false

    // 読み出しモードでは、直に書いても効かない
    a.Write(0x5010, 0x01uy)
    a.Write(0x5011, 99uy)
    a.Level |> should equal (-ExpansionVolume.Mmc5Pcm)

[<Fact>]
let ``PCM の 127 は、APU の DMC の 127 と同じ大きさ`` () =
    float (127 * ExpansionVolume.Mmc5Pcm) * ExpansionVolume.Unit
    |> should (equalWithin 0.001) (FsNes.Core.Apu.Mixer.tndOut 0 0 127)

let private blank () =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 2uy; 0x50uy |] 0 header 0 7

    match NesEmulator.LoadRomBytes(Array.append header (Array.zeroCreate 0xC000)) with
    | Ok emu -> emu
    | Error e -> failwith $"読み込めない {e}"

let private write (emu: NesEmulator) (writes: (int * int) list) =
    for addr, value in writes do
        NesMachine.write emu.Machine (uint16 addr) (byte value)

let private newBus () =
    let cart =
        { Header =
            { Mapper = 5
              PrgBanks = 2
              ChrBanks = 2
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate 0x8000
          ChrRom = Array.zeroCreate 0x4000
          PrgRam = Array.zeroCreate 0x10000 }

    Bus.create cart (Mapper.create cart |> Option.get) (PpuState.create ()) (PpuBus(cart.ChrRom, Horizontal))

let private writeBus (bus: BusState) (writes: (int * int) list) =
    for addr, value in writes do
        Bus.write bus (uint16 addr) (byte value) |> ignore

[<Fact>]
let ``PCM の IRQ は $5010 を読むと消える。覗くだけなら消えない`` () =
    let bus = newBus ()
    writeBus bus [ 0x5010, 0x80; 0x5011, 0 ]
    Bus.irqVisible bus |> should equal true
    Bus.peek bus 0x5010us |> should equal 0x81uy
    Bus.read bus 0x5010us |> snd |> should equal 0x81uy
    Bus.irqVisible bus |> should equal false
    Bus.read bus 0x5010us |> snd |> should equal 0x01uy

    writeBus bus [ 0x5010, 0x00; 0x5011, 0 ]
    Bus.irqVisible bus |> should equal false

// $E000 は CLI と無限ループ、$E010 は $5010 を読んで $00 を 1 増やす割り込みの処理
let private counting () =
    let bank = Array.zeroCreate<byte> 0x2000
    Array.blit [| 0x58uy; 0x4Cuy; 0x01uy; 0xE0uy |] 0 bank 0 4
    Array.blit [| 0xADuy; 0x10uy; 0x50uy; 0xE6uy; 0x00uy; 0x40uy |] 0 bank 0x10 6
    Array.blit [| 0x15uy; 0xE0uy; 0x00uy; 0xE0uy; 0x10uy; 0xE0uy |] 0 bank 0x1FFA 6
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 2uy; 0x50uy |] 0 header 0 7

    match NesMachine.loadRomBytes (Array.concat [ header; bank; bank; bank; bank; Array.zeroCreate 0x4000 ]) with
    | Ok machine -> machine
    | Error e -> failwith $"読み込めない {e}"

[<Fact>]
let ``PCM の IRQ で CPU が割り込みの処理へ飛び、$5010 を読むと 1 回で終わる`` () =
    let machine = counting ()

    let run () =
        for _ in 1..50 do
            NesMachine.stepInPlace machine |> ignore

        (NesMachine.ram machine)[0]

    run () |> should equal 0uy
    NesMachine.write machine 0x5010us 0x80uy
    NesMachine.write machine 0x5011us 0uy
    run () |> should equal 1uy
    NesMachine.write machine 0x5011us 0uy
    run () |> should equal 2uy
    NesMachine.write machine 0x5010us 0uy
    NesMachine.write machine 0x5011us 0uy
    run () |> should equal 2uy

let private tone =
    [ 0x5015, 3
      0x5000, 0xAF
      0x5002, 200
      0x5003, 1
      0x5004, 0x64
      0x5006, 80
      0x5007, 0
      0x5011, 40 ]

[<Fact>]
let ``鳴らし始めると音源の値を控え始め、APU はまとめて進めたまま`` () =
    let bus = newBus ()
    bus.ExpansionLive |> should equal false
    writeBus bus [ 0x5015, 0; 0x5000, 0x30; 0x5011, 0 ]
    bus.ExpansionLive |> should equal false
    writeBus bus tone
    bus.ExpansionLive |> should equal true
    bus.ApuDeferred |> should equal true

let private sound (emu: NesEmulator) =
    let e = emu :> IEmulator

    [| for _ in 1..12 do
           e.RunFrame()
           e.DrainAudio() |]
    |> Array.concat

[<Fact>]
let ``セーブを別の機械で読むと、同じ音が続く`` () =
    let emu = blank ()
    write emu tone

    for _ in 1..3 do
        (emu :> IEmulator).RunFrame()

    (emu :> IEmulator).DrainAudio() |> ignore
    let saved = (emu :> ISaveState).SaveState()
    let expected = sound emu
    Array.distinct expected |> Array.length |> should be (greaterThan 3)

    let other = blank ()
    (other :> ISaveState).LoadState saved
    (other :> ISaveState).SaveState() |> should equal saved
    (other :> IEmulator).DrainAudio() |> ignore
    sound other |> should equal expected

// 並びは Snapshot と同じ。矩形波 2 本、動いているか、半分の時計、240 Hz の位置、PCM、読み出しモード、IRQ の許可、IRQ の発生
let private everyField =
    Array.concat
        [ [| 2; 1; 1; 9; 321; 123; 4; 66; 1; 13; 8; 1 |]
          [| 3; 1; 1; 5; 777; 555; 6; 99; 1; 7; 11; 1 |]
          [| 1; 1; 4321; 40; 1; 1; 1 |] ]

[<Fact>]
let ``音源の欄は、どれもセーブから元どおりに戻る`` () =
    let restored (fields: int[]) =
        let audio = Mmc5Audio()
        audio.Restore fields
        audio.Snapshot()

    restored everyField |> should equal everyField

    for i in 0 .. everyField.Length - 1 do
        let fields = Array.updateAt i 0 everyField
        restored fields |> should equal fields

[<Fact>]
let ``音源を使ったセーブだけ版が 27 になり、欄の無いセーブは無音から始まる`` () =
    let emu = blank ()
    (SaveState.toDto emu.Machine).FormatVersion |> should equal 24
    write emu tone
    (SaveState.toDto emu.Machine).FormatVersion |> should equal 27

    let old =
        (nonNull (JsonNode.Parse(Encoding.UTF8.GetString((emu :> ISaveState).SaveState())))).AsObject()

    old.Remove "Mmc5Audio" |> should equal true
    old.["FormatVersion"] <- JsonValue.Create 24
    Mapper.hasExpansionAudio (NesMachine.mapper emu.Machine) |> should equal true
    (emu :> ISaveState).LoadState(Encoding.UTF8.GetBytes(old.ToJsonString()))
    (SaveState.toDto emu.Machine).Mmc5Audio |> should equal Array.empty<int>
    Mapper.hasExpansionAudio (NesMachine.mapper emu.Machine) |> should equal false
    NesMachine.apuDeferred emu.Machine |> should equal true

    for _ in 1..3 do
        (emu :> IEmulator).RunFrame()

    Mapper.expansionLevel (NesMachine.mapper emu.Machine) (NesMachine.cartridge emu.Machine)
    |> should equal 0

[<Fact>]
let ``まとめて進めないと決めた機械は、欄の無いセーブを読んでも 1 サイクルずつ進める`` () =
    let emu = blank ()
    NesMachine.setApuCatchUp false emu.Machine
    write emu tone

    let old =
        (nonNull (JsonNode.Parse(Encoding.UTF8.GetString((emu :> ISaveState).SaveState())))).AsObject()

    old.Remove "Mmc5Audio" |> should equal true
    old.["FormatVersion"] <- JsonValue.Create 24
    (emu :> ISaveState).LoadState(Encoding.UTF8.GetBytes(old.ToJsonString()))
    NesMachine.apuDeferred emu.Machine |> should equal false

[<Fact>]
let ``Advance: まとめて進めた結果が、1 サイクルずつ回した結果と同じ`` () =
    let rnd = System.Random(5005)

    for trial in 1..200 do
        let a = Mmc5Audio()
        let b = Mmc5Audio()

        let write addr value =
            a.Write(addr, byte value)
            b.Write(addr, byte value)

        let shuffle () =
            for addr in [ 0x5000; 0x5002; 0x5003; 0x5004; 0x5006; 0x5007 ] do
                write addr (rnd.Next 256)

            write 0x5015 (rnd.Next 4)

        if rnd.Next 4 <> 0 then
            shuffle ()

        for chunk in 1..6 do
            let n =
                match rnd.Next 3 with
                | 0 -> rnd.Next 20
                | 1 -> rnd.Next 600
                | _ -> rnd.Next(3 * QuarterFrame)

            for _ in 1..n do
                a.TickCpuCycle()

            b.Advance n

            Assert.Equal(
                $"#{trial}.{chunk} n={n} {a.Level} %A{a.Snapshot()}",
                $"#{trial}.{chunk} n={n} {b.Level} %A{b.Snapshot()}"
            )

            if rnd.Next 3 = 0 then
                shuffle ()
