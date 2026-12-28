module FsNes.Core.Tests.Unit.Input.PaddleScreenTests

open System
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Input

// パドルを読んで、値の X 座標に四角を置くプログラムを組み立てて走らせる。ボタンを押すと四角の色が変わる。
// 出典: https://www.nesdev.org/wiki/Arkanoid_controller

type private Wiring =
    { Kind: PaddleKind
      Position: byte * byte
      Button: byte * byte }

/// 読む番地の下位と bit
let private wirings =
    [ { Kind = NesPort1
        Position = 0x16uy, 0x10uy
        Button = 0x16uy, 0x08uy }
      { Kind = NesPort2
        Position = 0x17uy, 0x10uy
        Button = 0x17uy, 0x08uy }
      { Kind = FamicomExpansion
        Position = 0x17uy, 0x02uy
        Button = 0x16uy, 0x02uy } ]

/// つまみの位置（0〜255）と、プログラムが読む値
let private positions =
    [ 0, 0x4D; 51, 0x6D; 102, 0x8D; 153, 0xAD; 204, 0xCD; 255, 0xED ]

[<Literal>]
let private Line = 103

let private build (w: Wiring) : byte[] =
    let store (register: int) (value: byte) =
        [| 0xA9uy; value; 0x8Duy; byte register; byte (register >>> 8) |] // LDA #value / STA register

    let copy (zeroPage: byte) =
        [| 0xA5uy; zeroPage; 0x8Duy; 0x04uy; 0x20uy |] // LDA zp / STA $2004

    let waitVBlank = [| 0x2Cuy; 0x02uy; 0x20uy; 0x10uy; 0xFBuy |] // BIT $2002 / BPL

    let color (entry: byte) (value: byte) =
        Array.concat [ store 0x2006 0x3Fuy; store 0x2006 entry; store 0x2007 value ]

    let start =
        Array.concat
            [ [| 0x78uy; 0xD8uy |] // SEI / CLD
              store 0x2000 0uy
              store 0x2001 0uy
              waitVBlank
              waitVBlank
              color 0x00uy 0x0Fuy
              color 0x11uy 0x16uy
              color 0x15uy 0x2Auy
              store 0x2001 0x14uy ]

    let position, positionBit = w.Position
    let button, buttonBit = w.Button

    let frame =
        Array.concat
            [ waitVBlank
              store 0x2003 0uy
              store 0x2004 (byte (Line - 3))
              store 0x2004 0uy
              copy 0x11uy
              copy 0x10uy
              store 0x4016 1uy
              store 0x4016 0uy
              [| 0xA2uy; 8uy |] // LDX #8
              [| 0xADuy; position; 0x40uy; 0x29uy; positionBit; 0xC9uy; positionBit |] // LDA $40xx / AND / CMP
              [| 0x26uy; 0x10uy; 0xCAuy; 0xD0uy; 0xF4uy |] // ROL $10 / DEX / BNE
              [| 0xA5uy; 0x10uy; 0x49uy; 0xFFuy; 0x85uy; 0x10uy |] // LDA $10 / EOR #$FF / STA $10
              [| 0xADuy; button; 0x40uy; 0x29uy; buttonBit |] // LDA $40xx / AND
              [| 0xF0uy; 0x02uy; 0xA9uy; 0x01uy; 0x85uy; 0x11uy |] ] // BEQ / LDA #1 / STA $11

    let loop = 0x8000 + start.Length
    let prg = Array.zeroCreate<byte> 0x4000
    let code = Array.concat [ start; frame; [| 0x4Cuy; byte loop; byte (loop >>> 8) |] ] // JMP loop
    Array.blit code 0 prg 0 code.Length
    Array.blit [| 0x00uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x3FFA 6

    let chr = Array.zeroCreate<byte> 0x2000
    Array.fill chr 0 8 0xFFuy

    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |] 0 header 0 6
    Array.concat [ header; prg; chr ]

let private load (w: Wiring) : NesEmulator =
    match NesEmulator.LoadRomBytes(build w) with
    | Ok emu -> emu
    | Error e -> failwith $"{e}"

/// 四角の左端と、その色
let private square (emu: NesEmulator) : int * uint32 =
    let screen = emu :> IEmulator

    for _ in 1..6 do
        screen.RunFrame()

    let row = screen.FrameBuffer.[Line * 256 .. Line * 256 + 255]
    let left = row |> Array.findIndex (fun c -> c <> row.[0])
    left, row.[left]

[<Fact>]
let ``プログラムが読んだつまみの位置に四角が出て、ボタンで色が変わる`` () =
    let colors = FsNes.Core.Ppu.Palette.nesColors

    let wrong =
        [ for w in wirings do
              let emu = load w
              let input = emu :> IExpansionInput
              input.PaddleAttached <- Some w.Kind

              for position, value in positions do
                  for pressed in [ false; true ] do
                      input.SetPaddle(position, pressed)
                      let expected = value, colors.[if pressed then 0x2A else 0x16]
                      let actual = square emu

                      if actual <> expected then
                          $"{w.Kind}・つまみ {position}・ボタン {pressed}: 期待 {expected}、実際 {actual}" ]

    Assert.True(List.isEmpty wrong, String.Join('\n', wrong))

[<Fact>]
let ``パドルが無ければ、四角は右の端から動かない`` () =
    for w in wirings do
        let emu = load w
        (emu :> IExpansionInput).SetPaddle(0, true)
        Assert.Equal((255, FsNes.Core.Ppu.Palette.nesColors.[0x16]), square emu)
