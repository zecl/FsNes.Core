module FsNes.Core.Tests.Unit.Cpu.OamDmaApuRegisterTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Input
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.TestBusState

// 仕様: AccuracyCoin の APU Register Activation。$4015〜$4017 が読めるのは、止まっている CPU の番地が
// $4000〜$401F のあいだだけ。そのときは DMA の番地の下 5 ビットで選ばれ、$20 バイトごとに繰り返す

let private harness () : TestHarness =
    let h = TestHarness.create (CpuState.create ())
    let bus = h.Ctx.Bus
    Bus.write bus 0x4015us 0x04uy |> ignore
    Bus.write bus 0x400Bus 0xF0uy |> ignore
    Bus.write bus 0x4008us 0xFFuy |> ignore
    Bus.write bus 0x4017us 0x00uy |> ignore

    for _ in 1..29900 do
        Bus.passCycle bus 0x0000us

    h

let private strobe (h: TestHarness) : unit =
    Bus.setInput h.Ctx.Bus 0 0x01uy
    Bus.write h.Ctx.Bus 0x4016us 1uy |> ignore
    Bus.write h.Ctx.Bus 0x4016us 0uy |> ignore

let private dmaAt (pc: uint16) (page: byte) (h: TestHarness) : byte[] =
    h.Ctx.Cpu.PC <- pc
    Bus.write h.Ctx.Bus 0x4014us page |> ignore
    Array.copy h.Ctx.Bus.Ppu.Oam

let private frameIrq (h: TestHarness) : bool =
    Bus.readValue h.Ctx.Bus 0x4015us &&& 0x40uy <> 0uy

let private instruction (at: uint16) (opcode: byte) : CheatCode[] =
    [| opcode; 0x14uy; 0x40uy |]
    |> Array.mapi (fun i b ->
        { Address = at + uint16 i
          Value = b
          Compare = ValueNone })

let private stored (i: int) (value: byte) : byte =
    if i &&& 3 = 2 then value &&& 0xE3uy else value

[<Theory>]
[<InlineData(0x0200us)>]
[<InlineData(0x3FFFus)>]
[<InlineData(0x4020us)>]
[<InlineData(0x8000us)>]
let ``CPU の番地が外なら、ページ $40 の DMA は直前にバスに乗った値だけを写す`` (pc: uint16) =
    let h = harness ()
    let oam = dmaAt pc 0x40uy h
    Assert.Equal<byte[]>(Array.init 256 (fun i -> stored i 0x40uy), oam)

[<Fact>]
let ``CPU の番地が外なら、DMA は割り込みの旗を下ろさない`` () =
    let h = harness ()
    dmaAt 0x8000us 0x40uy h |> ignore
    Assert.True(frameIrq h)

[<Fact>]
let ``CPU の番地が外なら、DMA はコントローラーを進めない`` () =
    let h = harness ()
    strobe h
    dmaAt 0x8000us 0x40uy h |> ignore
    Assert.Equal(1uy, Bus.readValue h.Ctx.Bus 0x4016us &&& 1uy)

[<Theory>]
[<InlineData(0x4000us)>]
[<InlineData(0x4001us)>]
[<InlineData(0x401Fus)>]
let ``CPU の番地が中なら、DMA は $20 バイトごとに APU のレジスタを読む`` (pc: uint16) =
    let h = harness ()
    strobe h

    for _ in 1..8 do
        Bus.readValue h.Ctx.Bus 0x4016us |> ignore

    let expected =
        Array.init 256 (fun i ->
            let value =
                match i with
                | 0x15 -> 0x44uy
                | 0x16 -> 0x41uy
                | _ when i < 0x15 -> 0x50uy
                | _ when i < 0x35 -> 0x40uy
                | _ when i &&& 0x1F = 0x15 -> 0x04uy
                | _ when i &&& 0x1F = 0x16 -> 0x01uy
                | _ -> 0x00uy

            stored i value)

    Assert.Equal<byte[]>(expected, dmaAt pc 0x50uy h)
    Assert.False(frameIrq h)

[<Fact>]
let ``CPU の番地が中なら、RAM を写す DMA でもレジスタの所は入れ替わる`` () =
    let h = harness ()

    for i in 0..255 do
        h.Ctx.Bus.Ram.[0x300 + i] <- 0xA1uy

    let oam = dmaAt 0x4001us 0x03uy h
    Assert.Equal(0xA1uy, oam.[0x14])
    Assert.Equal(0x64uy, oam.[0x15])
    Assert.Equal(0xA0uy, oam.[0x17])
    Assert.Equal(0xA1uy, oam.[0x18])
    Assert.Equal(0x24uy, oam.[0x35])

[<Theory>]
[<InlineData(0x8Duy)>]
[<InlineData(0x8Euy)>]
[<InlineData(0x8Cuy)>]
[<InlineData(0x9Duy)>]
[<InlineData(0x99uy)>]
let ``止まる番地は、$4014 を書いた命令の次の番地になる`` (opcode: byte) =
    let run (start: uint16) =
        let h = harness ()
        let cpu = h.Ctx.Cpu
        cpu.A <- 0x50uy
        cpu.X <- if opcode = 0x8Euy then 0x50uy else 0uy
        cpu.Y <- if opcode = 0x8Cuy then 0x50uy else 0uy
        cpu.PC <- start

        h.Ctx.Bus.Cheats.Set(instruction start opcode)

        Cpu.stepContext h.Ctx |> ignore
        Assert.Equal(start + 3us, cpu.PC)
        h.Ctx.Bus.Ppu.Oam.[0x35]

    Assert.Equal(0x50uy, run 0x3FFCus)
    Assert.Equal(0x04uy, run 0x3FFDus)
    Assert.Equal(0x04uy, run 0x401Cus)
    Assert.Equal(0x50uy, run 0x401Dus)

/// OAM DMA のあいだに DMC が取った値。取らなかったら -1
let private sampleDuringDma (pc: uint16) (delay: int) : int =
    let h = TestHarness.create (CpuState.create ())
    let bus = h.Ctx.Bus
    h.PrgRom.[0x4015] <- 0x99uy
    Bus.write bus 0x4015us 0x04uy |> ignore
    Bus.write bus 0x400Bus 0xF0uy |> ignore
    let dmc = bus.Apu.Dmc
    dmc.SampleAddress <- 0xC015
    dmc.BytesRemaining <- 1
    dmc.SampleBuffer <- -1
    dmc.RateValue <- 4000
    dmc.DmaDelay <- delay
    bus.ApuBudget <- 0
    dmaAt pc 0x03uy h |> ignore
    bus.Apu.Dmc.SampleBuffer

[<Fact>]
let ``OAM DMA の途中で DMC が取る値も、CPU の番地が中のときだけレジスタと入れ替わる`` () =
    for delay in [ 1..20 ] @ [ 495..514 ] do
        Assert.Equal((delay, 0x99), (delay, sampleDuringDma 0x8000us delay))
        Assert.Equal((delay, 0x04), (delay, sampleDuringDma 0x4001us delay &&& 0x8F))

let private machine () : NesMachine =
    let rom = Array.zeroCreate<byte> (16 + 0x4000 + 0x2000)

    [ 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy ]
    |> List.iteri (fun i b -> rom.[i] <- b)

    match NesMachine.loadRomBytes rom with
    | Ok m -> m
    | Error e -> failwith $"{e}"

let private copied (pc: uint16) (m: NesMachine) : byte =
    (NesMachine.cheats m).Set(instruction pc 0x8Duy)
    let cpu = NesMachine.cpu m
    cpu.PC <- pc
    cpu.A <- 0x50uy
    NesMachine.stepInPlace m |> ignore
    (NesMachine.ppu m).Oam.[0x35]

[<Fact>]
let ``電源を入れたあともリセットのあとも、止まる番地は動いている CPU のもの`` () =
    let m = machine ()
    Assert.Equal(0x00uy, copied 0x3FFDus m)
    Assert.Equal(0x50uy, copied 0x0200us m)
    Assert.Equal(0x00uy, copied 0x3FFDus (NesMachine.softReset m))

[<Fact>]
let ``CPU を差し替えたら、止まる番地も新しい CPU のものになる`` () =
    let m = machine ()
    (NesMachine.cpu m).PC <- 0x4001us
    Assert.Equal(0x50uy, copied 0x0200us (NesMachine.withCpu (CpuState.create ()) m))
    Assert.Equal(0x00uy, copied 0x3FFDus (NesMachine.withCpu (CpuState.create ()) m))
