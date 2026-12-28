module FsNes.Core.Tests.Unit.Input.MicrophoneTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// ファミコンの 2P のマイク。出典: NESdev Standard_controller（$4016 の D2）

let private rom () =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 1uy
    header.[5] <- 1uy
    Array.concat [ header; Array.zeroCreate (16 * 1024); Array.zeroCreate (8 * 1024) ]

let private newBus () =
    match INes.parse (rom ()) with
    | Ok cart -> Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))
    | Error err -> failwithf "%A" err

/// frame コマ目に、ストローブしてから port を 1 回読む
let private readAt (bus: BusState) (frame: uint64) (port: uint16) : byte =
    bus.PpuLive.FrameCount <- frame
    Bus.write bus 0x4016us 1uy |> ignore
    Bus.write bus 0x4016us 0uy |> ignore
    let _, b = Bus.read bus port
    b

let private talking: MicrophoneState = { Microphone.initial with Held = true }

[<Fact>]
let ``声を出している間、$4016 の bit2 は半周期ごとに 0 と 1 が入れ替わる`` () =
    let half = Microphone.HalfWaveDots

    for wave in 0u .. 2u * half .. 20u * half do
        Microphone.read4016 wave talking |> should equal 0x04uy
        Microphone.read4016 (wave + half - 1u) talking |> should equal 0x04uy
        Microphone.read4016 (wave + half) talking |> should equal 0uy
        Microphone.read4016 (wave + 2u * half - 1u) talking |> should equal 0uy

[<Fact>]
let ``声を出している間、$4016 には 0 と 1 の両方が出て、$4017 には出ない`` () =
    let seen (port: uint16) =
        let bus = newBus ()
        bus.Microphone <- talking

        [ 0UL .. 17UL ]
        |> List.map (fun f -> readAt bus f port &&& 0x04uy)
        |> List.distinct
        |> List.sort

    seen 0x4016us |> should equal [ 0uy; 0x04uy ]
    seen 0x4017us |> should equal [ 0uy ]

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
[<InlineData(5)>]
[<InlineData(6)>]
[<InlineData(7)>]
[<InlineData(8)>]
let ``声を出している間、1〜8 コマおきのどれで読んでも、同じ値は 5 回までしか続かない`` (every: int) =
    let mutable longest = 0

    for first in 0u .. 97u .. 2u * Microphone.HalfWaveDots do
        let mutable last = 0xFFuy
        let mutable run = 0

        for i in 0u .. 99u do
            let bit = Microphone.read4016 (first + i * uint32 every * 89342u) talking
            run <- if bit = last then run + 1 else 1
            last <- bit
            longest <- max longest run

    Assert.True(longest <= 5, $"{every} コマおきで、同じ値が {longest} 回続いた")

[<Fact>]
let ``声が無いときと外したときは、bit2 は 0 のまま`` () =
    let bus = newBus ()
    bus.Microphone |> should equal Microphone.initial

    [ 0UL .. 5UL ]
    |> List.map (fun f -> readAt bus f 0x4016us &&& 0x04uy)
    |> should equal [ 0uy; 0uy; 0uy; 0uy; 0uy; 0uy ]

    bus.Microphone <- { Attached = false; Held = true }

    [ 0UL .. 5UL ]
    |> List.map (fun f -> readAt bus f 0x4016us &&& 0x04uy)
    |> should equal [ 0uy; 0uy; 0uy; 0uy; 0uy; 0uy ]

[<Fact>]
let ``声を足しても、ボタン・パドルの bit1・open bus の bit7-5 は変わらない`` () =
    let readWith (held: bool) =
        let bus = newBus ()
        bus.Paddle <- Paddle.attached FamicomExpansion |> Paddle.setInput 0 true
        Bus.setInput bus 0 0xFFuy
        bus.Microphone <- { Microphone.initial with Held = held }
        bus.PpuLive.FrameCount <- 0UL
        Bus.write bus 0x4016us 1uy |> ignore
        Bus.write bus 0x4016us 0uy |> ignore

        [ 0..7 ]
        |> List.map (fun _ ->
            bus.DataBus <- 0xA0uy
            snd (Bus.read bus 0x4016us))

    let off = readWith false
    let on = readWith true

    off |> List.iter (fun b -> b &&& 0xE3uy |> should equal 0xA3uy)
    List.map2 (fun a b -> a ^^^ b) off on |> should equal (List.replicate 8 0x04uy)

[<Fact>]
let ``フロントからは IExpansionInput の SetMicrophone で声を入れ、NesMachine で外せる`` () =
    match NesEmulator.LoadRomBytes(rom ()) with
    | Error err -> failwithf "%A" err
    | Ok e ->
        (e :> IExpansionInput).SetMicrophone true
        NesMachine.microphone e.Machine |> should equal { Attached = true; Held = true }
        NesMachine.setMicrophoneAttached false e.Machine |> ignore

        NesMachine.microphone e.Machine
        |> should equal { Attached = false; Held = true }

let private program (code: byte[]) : byte[] =
    let bytes = rom ()
    Array.blit code 0 bytes 16 code.Length
    bytes.[16 + 0x3FFC] <- 0x00uy
    bytes.[16 + 0x3FFD] <- 0x80uy
    bytes

// loop: LDA $4016 / AND #$04 / CMP $01 / BEQ loop / STA $01 / INC $02 / JMP loop
let private waitForChange =
    program
        [| 0xADuy
           0x16uy
           0x40uy
           0x29uy
           0x04uy
           0xC5uy
           0x01uy
           0xF0uy
           0xF7uy
           0x85uy
           0x01uy
           0xE6uy
           0x02uy
           0x4Cuy
           0x00uy
           0x80uy |]

// loop: LDA $4016 / AND #$04 / LDX $00 / STA $0200,X / INC $00 / JMP loop
let private record =
    program
        [| 0xADuy
           0x16uy
           0x40uy
           0x29uy
           0x04uy
           0xA6uy
           0x00uy
           0x9Duy
           0x00uy
           0x02uy
           0xE6uy
           0x00uy
           0x4Cuy
           0x00uy
           0x80uy |]

let private load (bytes: byte[]) (held: bool) : NesEmulator =
    match NesEmulator.LoadRomBytes bytes with
    | Error err -> failwithf "%A" err
    | Ok e ->
        (e :> IExpansionInput).SetMicrophone held
        e

let private stepFrame (m: NesMachine) : unit =
    let target = NesMachine.frameCount m + 1UL

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

let private runComparing (bytes: byte[]) (held: bool) (idleSkip: bool) (frames: int) : NesEmulator =
    let slow = (load bytes held).Machine
    let fast = load bytes held
    fast.IdleSkip <- idleSkip
    let state (m: NesMachine) = SaveState.serialize (SaveState.toDto m)

    for frame in 1..frames do
        stepFrame slow
        (fast :> IEmulator).RunFrame()
        Assert.True((state slow = state fast.Machine), $"{frame} フレーム目の状態が違う")

    fast

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``まとめて回しても 1 命令ずつ回しても、声の変わり目を同じ時刻に読む`` (idleSkip: bool) =
    let e = runComparing waitForChange true idleSkip 30
    let changes = int (NesMachine.peek e.Machine 0x02us)
    Assert.True(changes >= 205 && changes <= 208, $"30 コマで {changes} 回変わった")

    runComparing record true idleSkip 30 |> ignore

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``声が無いときは、読みつづけても一度も変わらない`` (idleSkip: bool) =
    let e = runComparing waitForChange false idleSkip 30
    NesMachine.peek e.Machine 0x02us |> should equal 0uy
