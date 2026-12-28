module FsNes.Core.Tests.Unit.Ppu.SkipPixelsTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

let private rom: byte[] =
    let prg = Array.zeroCreate<byte> 0x4000

    [ 0x78
      0xD8
      0xA2
      0xFF
      0x9A
      0x2C
      0x02
      0x20
      0x10
      0xFB
      0x2C
      0x02
      0x20
      0x10
      0xFB
      0xA9
      0x1E
      0x8D
      0x01
      0x20
      0x2C
      0x02
      0x20
      0x50
      0xFB
      0xEE
      0x00
      0x03
      0x2C
      0x02
      0x20
      0x70
      0xFB
      0x4C
      0x14
      0xC0 ]
    |> List.iteri (fun i b -> prg.[i] <- byte b)

    prg.[0x3FFC] <- 0x00uy
    prg.[0x3FFD] <- 0xC0uy

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           1uy
           1uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    // タイルの 8 行目だけ透明。最後の見える行（239）とスプライト 0 の行で BgLine の中身が変わる
    let chr = Array.init 0x2000 (fun i -> if i % 8 = 7 then 0uy else 0xFFuy)
    Array.concat [ header; prg; chr ]

let private powered () =
    match NesEmulator.LoadRomBytes rom with
    | Ok e -> e
    | Error x -> failwithf "%A" x

let private run (e: NesEmulator) (frames: int) =
    for _ in 1..frames do
        (e :> IEmulator).RunFrame()

let private state (e: NesEmulator) = (e :> ISaveState).SaveState()

[<Fact>]
let ``画素を書かずに進めても、描いて進めたときと同じ状態になる。スプライト 0 の当たりも同じ数だけ数える`` () =
    let drawn = powered ()
    run drawn 60

    let skipped = powered ()
    NesMachine.setSkipPixels skipped.Machine true
    run skipped 50
    NesMachine.setSkipPixels skipped.Machine false
    run skipped 10

    (NesMachine.ramView drawn.Machine).[0x0300] |> should be (greaterThan 30uy)
    state skipped |> should equal (state drawn)

[<Fact>]
let ``画素を書かずに進めたまま止めても、描いて進めたときと同じ状態になる`` () =
    let drawn = powered ()
    run drawn 60

    let skipped = powered ()
    NesMachine.setSkipPixels skipped.Machine true
    run skipped 60

    (NesMachine.ramView skipped.Machine).[0x0300]
    |> should equal (NesMachine.ramView drawn.Machine).[0x0300]

    state skipped |> should equal (state drawn)

[<Fact>]
let ``画素を書かないあいだは、画面の画は前のコマのまま`` () =
    let e = powered ()
    run e 10
    let shown = Array.copy (e :> IEmulator).FrameBuffer
    shown |> Array.distinct |> Array.length |> should be (greaterThan 0)
    NesMachine.setSkipPixels e.Machine true
    (NesMachine.ppu e.Machine).FrameBuffer.[0] <- 0x12345678u
    run e 5
    (NesMachine.ppu e.Machine).FrameBuffer.[0] |> should equal 0x12345678u
    NesMachine.setSkipPixels e.Machine false
    (NesMachine.ppuBus e.Machine).ForgetLine 0
    run e 1
    (NesMachine.ppu e.Machine).FrameBuffer.[0] |> should not' (equal 0x12345678u)

[<Theory; Trait("Category", "Rom")>]
[<InlineData("sprite_hit_tests/01.basics.nes")>]
[<InlineData("sprite_hit_tests/03.corners.nes")>]
[<InlineData("sprite_hit_tests/07.screen_bottom.nes")>]
[<InlineData("sprite_hit_tests/08.double_height.nes")>]
[<InlineData("sprite_hit_tests/09.timing_basics.nes")>]
[<InlineData("mmc3_test/1-clocking.nes")>]
[<InlineData("mmc3_test/4-scanline_timing.nes")>]
[<InlineData("mmc3_irq_tests/4.Scanline_timing.nes")>]
let ``試験 ROM を画素なしで回しても、描いて回したときと同じ状態になる`` (rel: string) =
    let load () =
        match NesEmulator.LoadRomBytes(System.IO.File.ReadAllBytes(TestRomPaths.rom rel)) with
        | Ok e -> e
        | Error x -> failwithf "%A" x

    let drawn = load ()
    run drawn 120

    let skipped = load ()
    NesMachine.setSkipPixels skipped.Machine true
    run skipped 120

    state skipped |> should equal (state drawn)
