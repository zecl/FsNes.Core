module FsNes.Core.Tests.Integration.Mapper.Mmc1A12Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Tests.Support

// MMC1_A12。スプライト 0 の行から、$6000 が読めなくなるたびに 1 行と数え、DELAY 回まで画面を灰色にする。
// 全部が灰色の行は、コマごとに 1〜2 行揺れ、DELAY が大きいほど長くなる（DELAY 58 で 62〜63 行）。実機の値は手元に無い。

[<Literal>]
let private Rom = "MMC1_A12/mmc1_a12.nes"

let private run (frames: int) (emu: NesEmulator) =
    for _ in 1..frames do
        (emu :> IEmulator).RunFrame()

let private press (button: NesButton) (emu: NesEmulator) =
    (emu :> IEmulator).SetInput(0, 1uy <<< NesButton.bit button)
    run 2 emu
    (emu :> IEmulator).SetInput(0, 0uy)
    run 4 emu

let private greyRows (emu: NesEmulator) =
    let fb = (emu :> IEmulator).FrameBuffer

    let grey (p: uint32) =
        let r, g, b = (p >>> 16) &&& 0xFFu, (p >>> 8) &&& 0xFFu, p &&& 0xFFu
        r = g && g = b

    [ for y in 0..239 do
          if Array.forall (fun x -> grey fb.[y * 256 + x]) [| 0..255 |] then
              y ]

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``MMC1_A12: 灰色の帯はおよそ DELAY 行で、ボタンで DELAY を変えると帯も変わる`` () =
    match NesEmulator.LoadRom(TestRomPaths.romPath "MMC1_A12" "mmc1_a12.nes") with
    | Error e -> failwith $"読み込めない {e}"
    | Ok emu ->
        run 60 emu

        let within (delay: int) =
            for _ in 1..8 do
                run 1 emu
                let rows = greyRows emu
                rows |> should equal [ List.head rows .. List.last rows ]
                rows.Length |> should be (greaterThanOrEqualTo (delay - 1))
                rows.Length |> should be (lessThanOrEqualTo (delay + delay / 10 + 2))

        within 16
        press Up emu
        within 26
        press Down emu
        press Down emu
        within 6

let private wramAfterBit4 (chrRamSize: int) =
    let cart: Cartridge =
        { Header =
            { Mapper = 1
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate (32 * 1024)
          ChrRom = [||]
          PrgRam = Array.zeroCreate 0x2000 }

    let mapper = Mapper.create cart |> Option.get
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror, chrRamSize, 0)
    let mutable bus = Bus.create cart mapper (PpuState.create ()) ppuBus

    let reg (addr: uint16) (value: int) =
        for i in 0..4 do
            bus <- Bus.write bus addr (byte ((value >>> i) &&& 1))

    reg 0x8000us 0x1E
    reg 0xA000us 0x10
    reg 0xC000us 0x10
    reg 0xE000us 0x00
    bus <- Bus.write bus 0x6000us 0x5Auy
    cart.PrgRam.[0]

[<Fact>]
let ``CHR RAM が 8KB の板だけ、CHR レジスタの bit4 で WRAM が閉じる`` () =
    wramAfterBit4 0x2000 |> should equal 0uy
    wramAfterBit4 0x4000 |> should equal 0x5Auy
    wramAfterBit4 0x8000 |> should equal 0x5Auy
