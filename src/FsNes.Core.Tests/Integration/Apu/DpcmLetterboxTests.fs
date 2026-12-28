module FsNes.Core.Tests.Integration.Apu.DpcmLetterboxTests

open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// dpcmletterbox。合否を出さず、画で判定する。
// スプライト 0 の当たりから DMC の IRQ までの時間を毎コマ測り、その IRQ で背景を出して消す。窓の中は十字キーで動く。
// 期待する画は、ROM の中の字・パレット・CHR と、ソースの命令のサイクルから作る。

[<Literal>]
let private Rom = "dpcmletterbox/dpcmletterbox.nes"

// 当たりから背景を出すまでが約 4188 サイクル。37 ライン目の水平帰線に落ちる
[<Literal>]
let private Top = 38

// 8 回目の IRQ から 19 回目までが 8 + 1 + 17 + 17 バイト（1 バイト 432 サイクル）。消す側の手順は 53 サイクル短い
[<Literal>]
let private Height = 163

// 当たりを取るために、画面の頭だけ背景が出る
[<Literal>]
let private Skip = 3

let private nametable (rom: byte[]) : byte[] =
    let prg address = rom.[16 + address - 0xC000]
    let names = Array.zeroCreate<byte> 0x3C0
    names.[1] <- 2uy

    for line in 0..9 do
        let entry = 0xC420 + 2 * line
        let text = int (prg entry) ||| (int (prg (entry + 1)) <<< 8)

        if text <> 0 then
            let mutable i = 0

            while prg (text + i) <> 0uy do
                names.[0xA2 + 64 * line + i] <- prg (text + i) * 2uy
                names.[0xC2 + 64 * line + i] <- prg (text + i) * 2uy + 1uy
                i <- i + 1

    names

let private picture (rom: byte[]) : int * int -> uint32[] =
    let names = nametable rom

    fun (cameraX, cameraY) ->
        [| for y in Skip..239 do
               for x in 0..255 do
                   if y < Top || y >= Top + Height then
                       Palette.nesColors.[0x00]
                   else
                       let row = (y - Top + cameraY) % 240
                       let column = x + cameraX

                       let tile =
                           if column < 256 then
                               int names.[row / 8 * 32 + column / 8]
                           else
                               0

                       let bit plane =
                           int rom.[16 + 0x4000 + tile * 16 + plane * 8 + row % 8] >>> (7 - column % 8)
                           &&& 1

                       Palette.nesColors.[int rom.[16 + 0x400 + bit 0 + 2 * bit 1]] |]

/// pad を押しながら進めて、カメラの位置から計算した画と違ったコマを返す
let private wrongFrames (emu: IEmulator) expected (pad: byte) (cameras: (int * int) list) : int list =
    emu.SetInput(0, pad)

    [ for frame, camera in List.indexed cameras do
          emu.RunFrame()
          emu.DrainAudio() |> ignore

          if Array.skip (Skip * 256) emu.FrameBuffer <> expected camera then
              frame ]

let private start () =
    let path = TestRomPaths.rom Rom

    match NesEmulator.LoadRom path with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        for _ in 1..60 do
            emu.RunFrame()

        emu, picture (File.ReadAllBytes path)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``dpcmletterbox は、DMC の IRQ で出す窓の端がどのコマでも動かない`` () =
    let emu, expected = start ()

    wrongFrames emu expected 0uy (List.replicate 600 (0, 40))
    |> should equal ([]: int list)

[<RomFact(Rom); Trait("Category", "Rom")>]
let ``dpcmletterbox は、十字キーで窓の中だけが 1 コマ 1 ドットずつ動く`` () =
    let emu, expected = start ()

    wrongFrames emu expected 0xA0uy [ for i in 1..240 -> min 216 i, min 80 (40 + i) ]
    |> should equal ([]: int list)

    wrongFrames emu expected 0x50uy [ for i in 1..240 -> max 0 (216 - i), max 0 (80 - i) ]
    |> should equal ([]: int list)
