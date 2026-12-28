module FsNes.Core.Tests.Unit.Cpu.CpuOpenBusTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.TestBusState

// 仕様: https://www.nesdev.org/wiki/Open_bus_behavior と https://www.nesdev.org/wiki/APU の Status ($4015)

let private harness (ram: (int * byte list) list) (pc: uint16) : TestHarness =
    let cpu = CpuState.create ()
    cpu.PC <- pc
    cpu.SP <- 0xF0uy
    let h = TestHarness.create cpu

    for at, bytes in ram do
        bytes |> List.iteri (fun i b -> h.Ctx.Bus.Ram.[at + i] <- b)

    h

let private step (h: TestHarness) =
    match TestHarness.stepHarness h with
    | Ok cpu -> cpu
    | Error e -> failwith $"{e}"

let private load (x: byte) (y: byte) (ram: (int * byte list) list) : byte =
    let h = harness ram 0x0200us
    h.Ctx.Cpu.X <- x
    h.Ctx.Cpu.Y <- y
    (step h).A

[<Fact>]
let ``絶対番地は、オペランドの上位が返る`` () =
    for low, high in
        [ 0x00uy, 0x40uy
          0x14uy, 0x40uy
          0x18uy, 0x40uy
          0xFFuy, 0x47uy
          0x00uy, 0x48uy
          0x00uy, 0x50uy
          0xFFuy, 0x5Fuy ] do
        Assert.Equal(high, load 0uy 0uy [ 0x200, [ 0xADuy; low; high ] ])

[<Fact>]
let ``添字でページをまたいでも、添字を足す前の上位が返る`` () =
    Assert.Equal(0x41uy, load 0x20uy 0uy [ 0x200, [ 0xBDuy; 0xF0uy; 0x41uy ] ])
    Assert.Equal(0x41uy, load 0uy 0x20uy [ 0x200, [ 0xB9uy; 0xF0uy; 0x41uy ] ])
    Assert.Equal(0x41uy, load 0uy 0x20uy [ 0x200, [ 0xB1uy; 0x10uy ]; 0x10, [ 0xF0uy; 0x41uy ] ])

[<Fact>]
let ``$4015 は bit 5 だけが open bus で、読んでもバスの値は変わらない`` () =
    let h = harness [ 0x200, [ 0xADuy; 0x15uy; 0x40uy ] ] 0x0200us
    let bus = h.Ctx.Bus
    Assert.Equal(0uy, (step h).A)

    for value in [ 0x20uy; 0xFFuy; 0xDFuy ] do
        Bus.write bus 0x0000us value |> ignore
        Assert.Equal(value &&& 0x20uy, Bus.readValue bus 0x4015us &&& 0x20uy)
        Assert.Equal(value, Bus.readValue bus 0x4018us)

[<Fact>]
let ``open bus の中で動くと、前の命令が最後に読み書きした値が次の命令になる`` () =
    let run (bus: byte) (ram: (int * byte list) list) (y: byte) =
        let h = harness ram 0x4100us
        h.Ctx.Cpu.Y <- y
        Bus.write h.Ctx.Bus 0x0300us bus |> ignore
        step h |> ignore
        Bus.readValue h.Ctx.Bus 0x4180us

    Assert.Equal(0x5Auy, run 0x68uy [ 0x1F1, [ 0x5Auy ] ] 0uy)
    Assert.Equal(0x77uy, run 0x84uy [] 0x77uy)
    Assert.Equal(0x99uy, run 0xA5uy [ 0xA5, [ 0x99uy ] ] 0uy)

[<Fact>]
let ``OAM DMA のあとは、最後に写した値がバスに残る`` () =
    let h = harness [ 0x3FF, [ 0x6Cuy ] ] 0x0200us
    Bus.write h.Ctx.Bus 0x4014us 0x03uy |> ignore
    Assert.Equal(0x6Cuy, Bus.readValue h.Ctx.Bus 0x4018us)

let private rom (code: byte list) : byte[] =
    let prg = Array.zeroCreate<byte> 0x8000
    code |> List.iteri (fun i b -> prg.[i] <- b)
    prg.[0x4000] <- 0xC7uy
    Array.blit [| 0x00uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x7FFA 6

    Array.concat
        [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0uy; 0uy |]
          Array.zeroCreate 8
          prg
          Array.zeroCreate 0x2000 ]

let private powered (bytes: byte[]) =
    match NesMachine.loadRomBytes bytes with
    | Ok m -> m
    | Error e -> failwith $"{e}"

[<Fact>]
let ``DMC の DMA が読んだ値がバスに残る`` () =
    let m = powered (rom [])
    NesMachine.write m 0x4010us 0x0Fuy
    NesMachine.write m 0x4012us 0x00uy
    NesMachine.write m 0x4013us 0x00uy
    NesMachine.write m 0x4015us 0x10uy
    let seen = [ for _ in 1..16 -> NesMachine.read m 0x4018us ]
    Assert.Equal(0x10uy, List.head seen)
    Assert.Equal(0xC7uy, List.last seen)

let private reload (edit: byte[] -> byte[]) (bytes: byte[]) (m: NesMachine) : NesMachine =
    SaveState.serialize (SaveState.toDto m)
    |> edit
    |> SaveState.deserialize
    |> Result.bind (SaveState.applyChecked (powered bytes))
    |> function
        | Ok m -> m
        | Error e -> failwith e

let private withoutDataBus (bytes: byte[]) : byte[] =
    let node =
        System.Text.Json.Nodes.JsonNode.Parse(System.Text.Encoding.UTF8.GetString bytes)
        |> nonNull
        |> _.AsObject()

    Assert.True(node.Remove "DataBus")
    System.Text.Encoding.UTF8.GetBytes(node.ToJsonString())

[<Fact>]
let ``open bus の中で止めたセーブは、バスの値も戻る。古いセーブは 0 になる`` () =
    let bytes = rom [ 0x4Cuy; 0x10uy; 0x41uy ]
    let m = powered bytes
    NesMachine.stepInPlace m |> ignore
    Assert.Equal(0x4110us, (NesMachine.cpu m).PC)
    Assert.Equal(0x41uy, NesMachine.read (reload id bytes m) 0x4018us)
    Assert.Equal(0uy, NesMachine.read (reload withoutDataBus bytes m) 0x4018us)
