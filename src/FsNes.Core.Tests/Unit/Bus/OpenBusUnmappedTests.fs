module FsNes.Core.Tests.Unit.Bus.OpenBusUnmappedTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// カートリッジも APU も答えない番地は、直前にバスに乗った値を返す。どの命令で何が乗るかは CpuOpenBusTests で見る

let private mkState () =
    let ppu = PpuState.create ()
    let ppuBus = PpuBus([||], Horizontal)

    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate 0x8000
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    let state = Bus.create cart Nrom ppu ppuBus
    state.DataBus <- 0xA5uy
    state

[<Theory>]
[<InlineData(0x4000us)>]
[<InlineData(0x4014us)>]
[<InlineData(0x4018us)>]
[<InlineData(0x401Fus)>]
[<InlineData(0x4020us)>]
[<InlineData(0x47FFus)>]
[<InlineData(0x4800us)>]
[<InlineData(0x4FFFus)>]
[<InlineData(0x5000us)>]
[<InlineData(0x5FFFus)>]
let ``答える回路が無い番地の read は、直前にバスに乗った値を返す`` (addr: uint16) =
    Bus.readValue (mkState ()) addr |> should equal 0xA5uy

[<Theory>]
[<InlineData(0x4000us)>]
[<InlineData(0x4018us)>]
[<InlineData(0x47FFus)>]
[<InlineData(0x5000us)>]
[<InlineData(0x5FFFus)>]
let ``答える回路が無い番地の peek は、read と同じ値を返す`` (addr: uint16) =
    Bus.peek (mkState ()) addr |> should equal 0xA5uy

[<Theory>]
[<InlineData(0x4016us)>]
[<InlineData(0x4017us)>]
let ``peek $4016 $4017 は open bus 部だけ返し bit0-4 は 0`` (addr: uint16) =
    // bit0〜4 は ShiftIndex を進めないと出せないので返さない
    Bus.peek (mkState ()) addr |> should equal 0xA0uy

[<Fact>]
let ``peek $4016 は ShiftIndex を進めない（副作用ゼロの契約）`` () =
    let state = mkState ()
    let latched = Bus.write (Bus.write state 0x4016us 1uy) 0x4016us 0uy

    Bus.peek latched 0x4016us |> ignore
    Bus.peek latched 0x4016us |> ignore
    Bus.peek latched 0x4016us |> ignore

    let _, afterPeeks = Bus.read latched 0x4016us

    // 比べる相手: peek をはさまずに read した場合
    let fresh = mkState ()
    let latched2 = Bus.write (Bus.write fresh 0x4016us 1uy) 0x4016us 0uy
    let _, noPeeks = Bus.read latched2 0x4016us

    afterPeeks |> should equal noPeeks

[<Theory>]
[<InlineData(0x4015us)>] // read でフレーム IRQ をクリアする副作用がある
[<InlineData(0x2002us)>] // read で VBlank クリア + w ラッチリセット
[<InlineData(0x2007us)>] // read で VRAM アドレスが進む
let ``peek $4015 と PPU 域は、読むと状態が変わるので 0 を返す`` (addr: uint16) =
    Bus.peek (mkState ()) addr |> should equal 0uy
