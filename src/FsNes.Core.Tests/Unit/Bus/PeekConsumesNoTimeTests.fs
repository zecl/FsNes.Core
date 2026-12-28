module FsNes.Core.Tests.Unit.Bus.PeekConsumesNoTimeTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// peek が時間を進めると、結果の $6000 を覗き続ける ROM テストのタイミングが狂う
// read も同じ測り方で見るのは、PPU が動いていないだけでも peek の側が通ってしまうから

let private mkState () =
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(Array.zeroCreate<byte> 0x2000, Horizontal)

    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.init 0x8000 (fun i -> byte i)
          ChrRom = Array.zeroCreate<byte> 0x2000
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart Nrom ppu ppuBus

/// PPU の時計を 1 つの整数にする
let private dots (state: BusState) =
    int64 state.Ppu.FrameCount * 89342L
    + int64 state.Ppu.Scanline * 341L
    + int64 state.Ppu.Cycle

[<Fact>]
let ``read は PPU を 1 CPU サイクル（3 ドット）進める（peek 側の目盛り合わせ）`` () =
    let state = mkState ()
    let before = dots state
    Bus.read state 0x6000us |> ignore
    dots state - before |> should equal 3L

[<Fact>]
let ``peek は PPU を 1 ドットも進めない（PRG-RAM $6000）`` () =
    let state = mkState ()
    let before = dots state

    // 1 回では出ない差も見えるように、100 回読む
    for _ in 1..100 do
        Bus.peek state 0x6000us |> ignore

    dots state - before |> should equal 0L

[<Fact>]
let ``peek は PPU を 1 ドットも進めない（RAM / PRG-ROM / 未マップ帯）`` () =
    let state = mkState ()
    let before = dots state

    for addr in [ 0x0005us; 0x0805us; 0x8000us; 0xFFFFus; 0x4200us ] do
        Bus.peek state addr |> ignore

    dots state - before |> should equal 0L

[<Fact>]
let ``peek と read は PRG-RAM で同じ値を返す（ROM テストの結果を peek で読める根拠）`` () =
    let state = mkState ()
    Bus.poke state 0x6000us 0x80uy |> should equal true

    Bus.peek state 0x6000us |> should equal (Bus.read state 0x6000us |> snd)
