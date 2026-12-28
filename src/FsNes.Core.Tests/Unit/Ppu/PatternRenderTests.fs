module FsNes.Core.Tests.Unit.Ppu.PatternRenderTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private peekOf (bytes: (uint16 * byte) list) : uint16 -> byte =
    let mem = Array.zeroCreate<byte> 0x4000

    for (a, v) in bytes do
        mem.[int a] <- v

    fun addr -> mem.[int (addr &&& 0x3FFFus)]

[<Fact>]
let ``tilePixels は 2bpp プレーンを合成する`` () =
    // row0: plane0 = 0xC0（col0,col1 = 1）, plane1 = 0x80（col0 = 1）
    let peek = peekOf [ 0x0000us, 0xC0uy; 0x0008us, 0x80uy ]
    let px = PatternRender.tilePixels peek 0x0000us
    px.Length |> should equal 64
    px.[0] |> should equal 3uy // lo=1, hi=1
    px.[1] |> should equal 1uy // lo=1, hi=0
    px.[2] |> should equal 0uy // 透明

[<Fact>]
let ``renderTable は 128x128 でタイルを 16x16 グリッドに配置する`` () =
    // タイル 1（base $0010）の row0 plane0 col0 をセット → グリッド上 (x=8, y=0) が色 1
    let peek = peekOf [ 0x0010us, 0x80uy ]
    let img = PatternRender.renderTable peek 0x0000us
    img.Length |> should equal (128 * 128)
    img.[0 * 128 + 8] |> should equal 1uy
    img.[0] |> should equal 0uy
