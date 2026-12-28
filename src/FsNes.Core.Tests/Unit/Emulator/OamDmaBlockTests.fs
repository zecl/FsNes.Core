module FsNes.Core.Tests.Unit.Emulator.OamDmaBlockTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

let private store (v: byte) (addr: int) =
    [| 0xA9uy; v; 0x8Duy; byte addr; byte (addr >>> 8) |]

// 1 周で 2 回 DMA をする。1 回目は VBlank の頭、2 回目は周ごとに長さの変わる待ちのあと。
// DMC は最も速い周期で鳴らし続けるので、写しの途中に DMC の読みが入る
let private rom (mapper: int) (mask: byte) (oamAddr: byte) (dmc: bool) : byte[] =
    let setup =
        Array.concat
            [ [| 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy |]
              store 0x40uy 0x4017
              [| 0xA2uy; 0x00uy; 0x8Auy; 0x9Duy; 0x00uy; 0x02uy; 0xE8uy; 0xD0uy; 0xF9uy |]
              (if dmc then
                   Array.concat
                       [ store 0x4Fuy 0x4010
                         store 0x00uy 0x4012
                         store 0xFFuy 0x4013
                         store 0x1Fuy 0x4015 ]
               else
                   [||])
              (if mapper = 69 then
                   Array.concat
                       [ store 0x0Euy 0x8000
                         store 0x34uy 0xA000
                         store 0x0Fuy 0x8000
                         store 0x02uy 0xA000
                         store 0x0Duy 0x8000
                         store 0x81uy 0xA000 ]
               else
                   [||])
              store mask 0x2001 ]

    let loop =
        Array.concat
            [ [| 0x2Cuy; 0x02uy; 0x20uy; 0x10uy; 0xFBuy |]
              store oamAddr 0x2003
              store 2uy 0x4014
              // PPU の開放バスを読み、音にして残す
              [| 0xADuy; 0x00uy; 0x20uy; 0x8Duy; 0x11uy; 0x40uy |]
              [| 0xE6uy
                 0x10uy
                 0xA6uy
                 0x10uy
                 0xFEuy
                 0x00uy
                 0x02uy
                 0xCAuy
                 0xD0uy
                 0xFAuy |]
              store 2uy 0x4014 ]

    let at = 0x8000 + setup.Length
    let prg = Array.zeroCreate<byte> 0x8000

    Array.concat [ setup; loop; [| 0x4Cuy; byte at; byte (at >>> 8) |] ]
    |> fun code -> Array.blit code 0 prg 0 code.Length

    if mapper = 69 then
        Array.blit prg 0 prg 0x6000 0x1000

    prg.[0x7000] <- 0x40uy
    Array.blit [| 0x00uy; 0xF0uy; 0x00uy; 0x80uy; 0x00uy; 0xF0uy |] 0 prg 0x7FFA 6

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           2uy
           1uy
           byte ((mapper &&& 0x0F) <<< 4)
           byte (mapper &&& 0xF0) |]

    Array.concat [ header; Array.zeroCreate 8; prg; Array.create 8192 0x5Auy ]

let private load (bytes: byte[]) : NesEmulator =
    match NesEmulator.LoadRomBytes bytes with
    | Ok e -> e
    | Error e -> failwith $"{e}"

// DMA の記録を取る機械は、1 バイトずつ写す
[<Theory>]
[<InlineData(0, 0x1E, 0x00, true)>]
[<InlineData(0, 0x1E, 0x00, false)>]
[<InlineData(0, 0x00, 0x05, true)>]
[<InlineData(0, 0x00, 0x05, false)>]
[<InlineData(69, 0x1E, 0x02, true)>]
[<InlineData(69, 0x00, 0x00, false)>]
let ``OAM DMA をまとめて写しても、1 バイトずつ写したときと音も画もセーブの中身も同じ`` (mapper: int, mask: int, oamAddr: int, dmc: bool) =
    let bytes = rom mapper (byte mask) (byte oamAddr) dmc
    let each, block = load bytes, load bytes
    let mutable copied = 0
    (NesMachine.busTap each.Machine).TraceDma(fun _ _ _ -> copied <- copied + 1)

    for frame in 1..90 do
        (each :> IEmulator).RunFrame()
        (block :> IEmulator).RunFrame()
        let _, a = NesMachine.drainAudio each.Machine
        let _, b = NesMachine.drainAudio block.Machine
        Assert.True((a = b), $"{frame} フレーム目の音が食い違った")

        Assert.True(
            ((NesMachine.ppu each.Machine).FrameBuffer = (NesMachine.ppu block.Machine).FrameBuffer),
            $"{frame} フレーム目の画が食い違った"
        )

        let state (m: NesMachine) = SaveState.serialize (SaveState.toDto m)
        Assert.True((state each.Machine = state block.Machine), $"{frame} フレーム目の状態が食い違った")

    Assert.True(copied > 60 * 512, $"DMA の読み書きが {copied} 回しか無い")
