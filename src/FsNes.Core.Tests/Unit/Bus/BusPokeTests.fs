module FsNes.Core.Tests.Unit.Bus.BusPokeTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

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
          // ROM が書き換わらないことを見るため、0 でない値を入れておく（$8000 = 0x00, $8001 = 0x01, ...）
          PrgRom = Array.init 0x8000 (fun i -> byte i)
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart Nrom ppu ppuBus

[<Fact>]
let ``WRAM の無いカートリッジでは、$6000-$7FFF に書いても残らず open bus が読める`` () =
    let state = mkState ()

    state.Cartridge <- { state.Cartridge with PrgRam = [||] }

    for address in [ 0x6000us; 0x7FFFus ] do
        Bus.poke state address 0x42uy |> should equal false
        Bus.write state address 0x42uy |> ignore
        state.DataBus <- 0x61uy
        Bus.readValue state address |> should equal 0x61uy
        Bus.peek state address |> should equal 0x61uy

[<Fact>]
let ``poke は RAM に書けて peek で読み戻せる（true 返す）`` () =
    let state = mkState ()
    Bus.poke state 0x0005us 0x42uy |> should equal true
    Bus.peek state 0x0005us |> should equal 0x42uy

[<Fact>]
let ``poke のミラー: $0805 は $0005 と同一 RAM セル`` () =
    let state = mkState ()
    Bus.poke state 0x0805us 0xABuy |> should equal true
    Bus.peek state 0x0005us |> should equal 0xABuy

[<Fact>]
let ``poke は PRG-RAM($6000) に書けて読み戻せる`` () =
    let state = mkState ()
    Bus.poke state 0x6000us 0x37uy |> should equal true
    Bus.peek state 0x6000us |> should equal 0x37uy

[<Fact>]
let ``poke は PRG-ROM($8000) を書き換えず false を返す`` () =
    let state = mkState ()
    let before = Bus.peek state 0x8000us
    Bus.poke state 0x8000us 0x99uy |> should equal false
    Bus.peek state 0x8000us |> should equal before

[<Fact>]
let ``poke は IO レジスタ域($2000)を弾いて false を返す`` () =
    let state = mkState ()
    Bus.poke state 0x2000us 0x55uy |> should equal false
    Bus.poke state 0x4015us 0x55uy |> should equal false
