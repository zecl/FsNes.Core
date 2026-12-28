module FsNes.Core.Tests.Unit.Emulator.ApuCatchUpCpuTests

open Xunit
open FsNes.Core.Emulator

let private rom (dmc: bool) (pad: int) (body: byte[]) : byte[] =
    let setup =
        [ [| 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy |]
          [| 0xA9uy; 0x00uy; 0x8Duy; 0x17uy; 0x40uy |]
          (if dmc then
               [| 0xA9uy
                  0x8Fuy
                  0x8Duy
                  0x10uy
                  0x40uy
                  0xA9uy
                  0x00uy
                  0x8Duy
                  0x13uy
                  0x40uy
                  0xA9uy
                  0x10uy
                  0x8Duy
                  0x15uy
                  0x40uy |]
           else
               [||])
          Array.create pad 0xEAuy
          [| 0x58uy |] ]
        |> Array.concat

    let loopAt = 0x8000 + setup.Length

    let main =
        Array.concat [ setup; body; [| 0x4Cuy; byte (loopAt &&& 0xFF); byte (loopAt >>> 8) |] ]

    let irq =
        Array.concat
            [ [| 0x48uy; 0xADuy; 0x15uy; 0x40uy; 0xE6uy; 0x11uy |]
              (if dmc then
                   [| 0xA9uy; 0x10uy; 0x8Duy; 0x15uy; 0x40uy |]
               else
                   [||])
              [| 0x68uy; 0x40uy |] ]

    let prg = Array.zeroCreate<byte> 16384
    Array.blit main 0 prg 0 main.Length
    Array.blit irq 0 prg 0x1000 irq.Length
    prg.[0x1100] <- 0x40uy
    Array.blit [| 0x00uy; 0x91uy; 0x00uy; 0x80uy; 0x00uy; 0x90uy |] 0 prg 0x3FFA 6
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
    Array.concat [ header; Array.zeroCreate 10; prg; Array.zeroCreate 8192 ]

let private bodies =
    [ [| 0xE6uy; 0x10uy |]
      [| 0xEAuy; 0xE6uy; 0x10uy |]
      [| 0xA5uy; 0x10uy; 0xE6uy; 0x10uy |]
      [| 0xEEuy; 0x00uy; 0x03uy; 0xEAuy |] ]

let private machine (bytes: byte[]) (deferred: bool) : NesMachine =
    match NesMachine.loadRomBytes bytes with
    | Ok m ->
        NesMachine.setApuCatchUp deferred m
        m
    | Error e -> failwith $"{e}"

let private step (m: NesMachine) : unit =
    match NesMachine.stepInPlace m with
    | ValueSome e -> failwith $"{e}"
    | ValueNone -> ()

let private line (m: NesMachine) : string =
    let c = NesMachine.cpu m
    $"PC={c.PC:X4} A={c.A:X2} X={c.X:X2} Y={c.Y:X2} P={c.P:X2} SP={c.SP:X2} cyc={c.Cycles}"

let private run (dmc: bool) (pad: int) (body: int) : unit =
    let bytes = rom dmc pad bodies.[body]
    let slow = machine bytes false
    let fast = machine bytes true
    let mutable irqs = 0

    while (NesMachine.cpu slow).Cycles < 130_000.0 do
        let before = (NesMachine.cpu slow).PC
        step slow
        step fast
        let a = line slow
        let b = line fast

        if a <> b then
            failwith $"dmc={dmc} pad={pad} body={body}: ${before:X4} の命令の後で食い違った。毎サイクル [{a}] / 追いつき [{b}]"

        if (NesMachine.cpu slow).PC = 0x9000us then
            irqs <- irqs + 1

    Assert.True(irqs >= 4, $"dmc={dmc} pad={pad} body={body}: IRQ が {irqs} 回しか入らなかった")

[<Fact>]
let ``フレーム IRQ をまたぐ命令の並びが、毎サイクルの道と同じ`` () =
    for pad in 0..5 do
        for body in 0 .. bodies.Length - 1 do
            run false pad body

[<Fact>]
let ``DMC の IRQ と DMA をまたぐ命令の並びが、毎サイクルの道と同じ`` () =
    for pad in 0..5 do
        for body in 0 .. bodies.Length - 1 do
            run true pad body
