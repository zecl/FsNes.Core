module FsNes.Core.Tests.Unit.Cpu.StrobeRmwTests

open Xunit
open FsNes.Core.Apu
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// 仕様: AccuracyCoin の Controller Strobing。$4016 に書いた値がコントローラーへ届くのは get から put へ変わるとき。
// 2 サイクル続けて書く命令の 1 回目が put なら、届く前に 2 回目で書き換わる

/// 8 個のボタンを読み切ってあり、$4016 の読み出しは $41 になる。firstWriteOnGet は 1 回目の書き込みのサイクル
let private harness (firstWriteOnGet: bool) (opcode: byte) : TestHarness =
    let cpu = CpuState.create ()
    cpu.PC <- 0x0200us
    cpu.SP <- 0xF0uy
    let h = TestHarness.create cpu
    let bus = h.Ctx.Bus

    [ opcode; 0x16uy; 0x40uy ] |> List.iteri (fun i b -> bus.Ram.[0x200 + i] <- b)

    for _ in 1..8 do
        Bus.readValue bus 0x4016us |> ignore

    Bus.readValue bus 0x0000us |> ignore

    if bus.Apu.EvenCycle <> firstWriteOnGet then
        Bus.readValue bus 0x0000us |> ignore

    Assert.Equal(firstWriteOnGet, bus.Apu.EvenCycle)
    // 命令の 5 サイクル目が 1 回目の書き込み。1 つ足して偶奇をそろえる
    Bus.readValue bus 0x0000us |> ignore
    h

let private step (h: TestHarness) : unit =
    match TestHarness.stepHarness h with
    | Ok _ -> ()
    | Error e -> failwith $"{e}"

let private next (h: TestHarness) : int =
    int (Bus.readValue h.Ctx.Bus 0x4016us &&& 1uy)

/// 1 回目に $41、2 回目に $40 を書く命令
[<Theory>]
[<InlineData(0xCEuy)>]
[<InlineData(0xCFuy)>]
let ``1 回目が get なら、1 サイクルのストローブが届いて読み直しになる`` (opcode: byte) =
    let h = harness true opcode
    step h
    Assert.Equal(0, next h)

[<Theory>]
[<InlineData(0xCEuy)>]
[<InlineData(0xCFuy)>]
let ``1 回目が put なら、ストローブは届かず読み終わったまま`` (opcode: byte) =
    let h = harness false opcode
    step h
    Assert.Equal(1, next h)

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``2 回目の書き込みは、どちらのサイクルでも届く`` (onGet: bool) =
    let h = harness onGet 0xEEuy

    h.Ctx.Bus.Controllers.[0] <-
        { h.Ctx.Bus.Controllers.[0] with
            ShiftIndex = 0 }

    step h
    Assert.True(h.Ctx.Bus.Controllers.[0].Strobe)

[<Fact>]
let ``届かない書き込みも、書き込みとして知らせる`` () =
    let h = harness false 0xCEuy
    let seen = ResizeArray()

    h.Ctx.Bus.Tap.Set(
        Array.create 65536 3uy,
        fun k a v _ ->
            if k = Write then
                seen.Add(a, v)
    )

    step h
    Assert.Equal<_ list>([ 0x4016us, 0x41uy; 0x4016us, 0x40uy ], List.ofSeq seen)
