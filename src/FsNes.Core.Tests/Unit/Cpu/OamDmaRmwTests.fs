module FsNes.Core.Tests.Unit.Cpu.OamDmaRmwTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// 仕様: https://www.nesdev.org/wiki/DMA （CPU を止められるのは読むサイクルだけ）。
// 読み替えて書く命令は 2 サイクル続けて書くので、止まるのは 2 回目のあとになる

let private harness (opcode: byte) : TestHarness =
    let cpu = CpuState.create ()
    cpu.PC <- 0x0200us
    cpu.SP <- 0xF0uy
    let h = TestHarness.create cpu

    [ opcode; 0x14uy; 0x40uy ]
    |> List.iteri (fun i b -> h.Ctx.Bus.Ram.[0x200 + i] <- b)

    h

let private step (h: TestHarness) : unit =
    match TestHarness.stepHarness h with
    | Ok _ -> ()
    | Error e -> failwith $"{e}"

let private cycles (h: TestHarness) : int =
    let dots () =
        h.Ctx.Bus.Ppu.Scanline * 341 + h.Ctx.Bus.Ppu.Cycle

    let before = dots ()
    step h
    (dots () - before) / 3

[<Theory>]
[<InlineData(0x0Euy)>]
[<InlineData(0x2Euy)>]
[<InlineData(0x4Euy)>]
[<InlineData(0x6Euy)>]
[<InlineData(0xCEuy)>]
[<InlineData(0xEEuy)>]
[<InlineData(0x0Fuy)>]
[<InlineData(0x2Fuy)>]
[<InlineData(0x4Fuy)>]
[<InlineData(0x6Fuy)>]
[<InlineData(0xCFuy)>]
[<InlineData(0xEFuy)>]
let ``読み替えて書く命令で $4014 を書くと、OAM DMA は 1 回だけ走る`` (opcode: byte) =
    Assert.InRange(cycles (harness opcode), 6 + 513, 6 + 514)

[<Fact>]
let ``写すページは、2 回目に書いた値になる`` () =
    let h = harness 0x0Euy

    for i in 0..255 do
        h.PrgRom.[i] <- byte i ^^^ 0xA5uy

    step h
    Assert.Equal(0xA5uy, h.Ctx.Bus.Ppu.Oam.[0])
    Assert.Equal(0x5Auy, h.Ctx.Bus.Ppu.Oam.[255])

[<Fact>]
let ``書き込みは 2 回とも知らせる`` () =
    let h = harness 0xEEuy
    let seen = ResizeArray()

    h.Ctx.Bus.Tap.Set(
        Array.create 65536 3uy,
        fun k a v _ ->
            if k = Write then
                seen.Add(a, v)
    )

    step h
    Assert.Equal<_ list>([ 0x4014us, 0x40uy; 0x4014us, 0x41uy ], List.ofSeq seen)
