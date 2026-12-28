module FsNes.Core.Tests.Unit.Ppu.PpuMidLineAddrTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 1 ラインは cycle 256 でまとめて描く。途中で CHR が切り替わると、そこまでのタイルを先に取り、ラインの頭の V を BgFetchV に写す
// Y の加算がその写しから作られると、あとから $2006 で書いた V が消えて、次のラインは元の行の続きになる

/// 可視ライン 10・BG と SPR 有効・V は 15 行目の fine Y 7。CHR を切り替えられる CNROM。
let private mkBus (cycle: int) =
    let ppu =
        { PpuState.create () with
            Mask = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable
            Scanline = 10
            Cycle = cycle
            V = 0x7DE7us
            T = 0x0306us }

    let cart =
        { Header =
            { Mapper = 3
              PrgBanks = 2
              ChrBanks = 4
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = Array.zeroCreate<byte> (4 * 0x2000)
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart (Cnrom Mapper3.initial) ppu (PpuBus(cart.ChrRom, Horizontal))

/// RAM への空書き込みで PPU を進める（1 回 3 dot）。次のラインの頭まで。
let private runToNextLine (bus: BusState) =
    let mutable b = bus

    while b.Ppu.Scanline = 10 do
        b <- Bus.write b 0x0000us 0uy

    b

let private coarseY (v: uint16) = int (v >>> 5) &&& 31
let private fineY (v: uint16) = int (v >>> 12) &&& 7

/// $02 / $C0 ＝ 22 行目・fine Y 0。
let private write22 (b: BusState) =
    let b = Bus.write b 0x2006us 0x02uy
    Bus.write b 0x2006us 0xC0uy

[<Fact>]
let ``CHR を切り替えたあとに $2006 で V を差し替えても、次のラインはその行の続きになる`` () =
    let b = mkBus 150
    let b = Bus.write b 0x8000us 1uy // 途中の CHR 切り替え。ここまでのタイルを先に取る
    let b = write22 b
    b.Ppu.Cycle |> should be (lessThan 256)

    let b = runToNextLine b
    // 新しい V に Y の加算が掛かる（fine Y 0 → 1）。写した前の V に掛かると、16 行目の fine Y 0 になる
    coarseY b.Ppu.V |> should equal 22
    fineY b.Ppu.V |> should equal 1

[<Fact>]
let ``対照: CHR を切り替えずに $2006 を書くと、描き始めが新しい V を写すので同じ結果になる`` () =
    let b = mkBus 150
    let b = write22 b

    let b = runToNextLine b
    coarseY b.Ppu.V |> should equal 22
    fineY b.Ppu.V |> should equal 1

[<Fact>]
let ``対照: cycle 256 の後に書いた $2006 は、Y 加算を受けずにそのまま次のラインになる`` () =
    let b = mkBus 262
    let b = write22 b
    b.Ppu.Scanline |> should equal 10

    let b = runToNextLine b
    coarseY b.Ppu.V |> should equal 22
    fineY b.Ppu.V |> should equal 0
