module FsNes.Core.Tests.Unit.Cpu.UnstableStoreDmaTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// 仕様: AccuracyCoin の SHA・SHS・SHY・SHX の 7 番と nesdev の Programming with unofficial opcodes。
// 書き込みの 1 つ前の読みで DMC の DMA が CPU を止めると、上位バイト + 1 との AND が外れる

[<Literal>]
let private Pointer = 0x40uy

/// 書く値が A・X・Y のどれでも $FF になるようにして、番地のずらしは $20
let private harness (opcode: byte) (target: uint16) : TestHarness =
    let cpu = CpuState.create ()
    cpu.PC <- 0x0200us
    cpu.SP <- 0xF0uy
    cpu.A <- 0x8Fuy
    cpu.X <- if opcode = 0x9Cuy then 0x20uy else 0x8Fuy
    cpu.Y <- if opcode = 0x9Cuy then 0x8Fuy else 0x20uy
    let h = TestHarness.create cpu
    let ram = h.Ctx.Bus.Ram
    let lo, hi = byte target, byte (target >>> 8)

    let program =
        if opcode = 0x93uy then
            [ opcode; Pointer ]
        else
            [ opcode; lo; hi ]

    program |> List.iteri (fun i b -> ram.[0x200 + i] <- b)
    ram.[int Pointer] <- lo
    ram.[int Pointer + 1] <- hi
    h

let private startDmc (h: TestHarness) (wait: int) : unit =
    let bus = h.Ctx.Bus
    Bus.write bus 0x4010us 0x4Fuy |> ignore
    Bus.write bus 0x4013us 0x00uy |> ignore
    Bus.write bus 0x4015us 0x10uy |> ignore

    for _ in 1..wait do
        Bus.passCycle bus 0x0000us

/// 命令のあいだに DMA が CPU を止めた番地と、DMA が取った番地
let private step (h: TestHarness) : ResizeArray<uint16> =
    let seen = ResizeArray()
    h.Ctx.Bus.Tap.TraceDma(fun _ a _ -> seen.Add a)

    match TestHarness.stepHarness h with
    | Ok _ -> seen
    | Error e -> failwith $"{e}"

[<Theory>]
[<InlineData(0x93uy)>]
[<InlineData(0x9Fuy)>]
[<InlineData(0x9Buy)>]
[<InlineData(0x9Cuy)>]
[<InlineData(0x9Euy)>]
let ``書き込みの前の読みで DMA が入ったときだけ、上位バイトとの AND が外れる`` (opcode: byte) =
    let mutable onRead = 0
    let mutable elsewhere = 0
    let mutable quiet = 0

    for wait in 400..520 do
        let h = harness opcode 0x0410us
        startDmc h wait
        let seen = step h
        let halted = seen.Contains 0x0430us

        if halted then onRead <- onRead + 1
        elif seen.Count > 0 then elsewhere <- elsewhere + 1
        else quiet <- quiet + 1

        Assert.Equal((if halted then 0x8Fuy else 0x05uy), h.Ctx.Bus.Ram.[0x0430])

    Assert.True(onRead > 0 && elsewhere > 0 && quiet > 0, $"{onRead} {elsewhere} {quiet}")

[<Theory>]
[<InlineData(0x93uy)>]
[<InlineData(0x9Fuy)>]
[<InlineData(0x9Buy)>]
[<InlineData(0x9Cuy)>]
[<InlineData(0x9Euy)>]
let ``ページをまたぐと、DMA が入っても番地の上位は化けたまま`` (opcode: byte) =
    let mutable onRead = 0

    for wait in 400..520 do
        // またぐ前の読みは $02F0 + $20 → $0210、書き込みは ($03 & $8F) → $0310
        let h = harness opcode 0x02F0us
        startDmc h wait
        let halted = (step h).Contains 0x0210us

        if halted then
            onRead <- onRead + 1

        Assert.Equal((if halted then 0x8Fuy else 0x03uy), h.Ctx.Bus.Ram.[0x0310])

    Assert.True(onRead > 0)

[<Fact>]
let ``ページをまたぐと、書き込みの番地の上位は値との AND になる`` () =
    let mutable onRead = 0

    for wait in 400..520 do
        let h = harness 0x9Euy 0x06F0us
        h.Ctx.Cpu.X <- 0x05uy
        startDmc h wait

        if (step h).Contains 0x0610us then
            onRead <- onRead + 1

        Assert.Equal(0x05uy, h.Ctx.Bus.Ram.[0x0510])
        Assert.Equal(0uy, h.Ctx.Bus.Ram.[0x0710])

    Assert.True(onRead > 0)

[<Theory>]
[<InlineData(0x93uy, 6)>]
[<InlineData(0x9Fuy, 5)>]
[<InlineData(0x9Buy, 5)>]
[<InlineData(0x9Cuy, 5)>]
[<InlineData(0x9Euy, 5)>]
let ``空読みは 1 回だけで、番地は桁上がりの前`` (opcode: byte, cycles: int) =
    let h = harness opcode 0x02F0us
    let reads = ResizeArray()

    h.Ctx.Bus.Tap.Set(
        Array.create 65536 3uy,
        fun k a _ _ ->
            if k = Read && a >= 0x0210us then
                reads.Add a
    )

    match TestHarness.stepHarness h with
    | Ok s -> Assert.Equal(float cycles, s.Cycles - (CpuState.create ()).Cycles)
    | Error e -> failwith $"{e}"

    Assert.Equal<_ list>([ 0x0210us ], List.ofSeq reads)
