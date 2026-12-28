module FsNes.Core.Tests.Unit.Apu.LengthCounterWriteTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

// チャンネルごとの (止めと音量のレジスタ, 長さのレジスタ, 止めの bit)
let private channels =
    [ 0x4000us, 0x4003us, 0x20uy
      0x4004us, 0x4007us, 0x20uy
      0x4008us, 0x400Bus, 0x80uy
      0x400Cus, 0x400Fus, 0x20uy ]

let private lengths (apu: ApuState) =
    [ apu.Pulse1.LengthCounter
      apu.Pulse2.LengthCounter
      apu.Triangle.LengthCounter
      apu.Noise.LengthCounter ]

// 長さを数えるサイクルの before サイクル前で止めた APU。長さは 2（$18）か 0
let private at (mode: byte) (clockAt: int) (before: int) (halt: bool) (loaded: bool) =
    let apu = Apu.initial ()
    Apu.writeRegister apu 0x4015us 0x0Fuy |> ignore

    for ctrl, length, bit in channels do
        Apu.writeRegister apu ctrl (if halt then bit else 0uy) |> ignore

        if loaded then
            Apu.writeRegister apu length 0x18uy |> ignore

    apu.FrameCounter.Mode5Step <- (mode = 0x80uy)
    apu.FrameCounter.Cycle <- clockAt - before
    apu

let private clocks = [ 0x00uy, 14913; 0x00uy, 29829; 0x80uy, 14913; 0x80uy, 37281 ]

let private afterWrite (before: int) (halt: bool) (loaded: bool) (write: ApuState -> unit) =
    clocks
    |> List.map (fun (mode, clockAt) ->
        let apu = at mode clockAt before halt loaded
        write apu

        for _ in 1..before do
            Apu.tickCpuCycle apu 0 |> ignore

        lengths apu)
    |> List.distinct

let private writeHalt (halt: bool) (apu: ApuState) =
    for ctrl, _, bit in channels do
        Apu.writeRegister apu ctrl (if halt then bit else 0uy) |> ignore

// 長さ 254（$08）
let private reload (apu: ApuState) =
    for _, length, _ in channels do
        Apu.writeRegister apu length 0x08uy |> ignore

let private all (n: int) = [ [ n; n; n; n ] ]

[<Fact>]
let ``止めを数える直前に書いても、その回は数える`` () =
    afterWrite 1 false true (writeHalt true) |> should equal (all 1)

[<Fact>]
let ``止めを数える 2 サイクル前に書けば、その回は数えない`` () =
    afterWrite 2 false true (writeHalt true) |> should equal (all 2)

[<Fact>]
let ``止めを外すのを数える直前に書いても、その回は数えない`` () =
    afterWrite 1 true true (writeHalt false) |> should equal (all 2)

[<Fact>]
let ``止めを外すのを数える 2 サイクル前に書けば、その回から数える`` () =
    afterWrite 2 true true (writeHalt false) |> should equal (all 1)

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``長さが 0 なら、止めを書き換えても 0 のまま`` (halt: bool) =
    afterWrite 1 halt false (writeHalt (not halt)) |> should equal (all 0)

[<Theory>]
[<InlineData(true, 2)>]
[<InlineData(false, 1)>]
let ``止めに同じ値を書いても、数え方は変わらない`` (halt: bool, expected: int) =
    afterWrite 1 halt true (writeHalt halt) |> should equal (all expected)

[<Theory>]
[<InlineData(true, 2)>]
[<InlineData(false, 1)>]
let ``長さが残っているとき、数える直前の積み直しは無視する`` (halt: bool, expected: int) =
    afterWrite 1 halt true reload |> should equal (all expected)

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``長さが 0 のとき、数える直前の積み直しは減らさずに効く`` (halt: bool) =
    afterWrite 1 halt false reload |> should equal (all 254)

[<Theory>]
[<InlineData(true, 254)>]
[<InlineData(false, 253)>]
let ``数える 2 サイクル前の積み直しは、効いてから数える`` (halt: bool, expected: int) =
    afterWrite 2 halt true reload |> should equal (all expected)

[<Fact>]
let ``$4017 のあとの待ちのあいだは、直前とみなさない`` () =
    let apu = at 0x00uy 14913 1 false true
    apu.FrameCounter.ResetDelay <- 2
    reload apu
    Apu.tickCpuCycle apu 0 |> ignore
    lengths apu |> should equal [ 254; 254; 254; 254 ]
