module FsNes.Core.Tests.Integration.Ppu.NmiSyncTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// nmi_sync の demo_ntsc。合否を出さず、画で判定する。
// readme: 時間を合わせて $2001 に書いた線が、上下のスプライトの線と左端がそろう。左端の 1 ドットだけ、1 コマおきに消える。
// 書き込みは y=121 の x=80 と x=81 に、1 コマおきに来る。

[<Literal>]
let private Demo = "nmi_sync/demo_ntsc.nes"

let private edges (fb: uint32[]) (y: int) : int * int =
    let lit =
        [ for x in 0..255 do
              if fb.[y * 256 + x] &&& 0xFFFFFFu <> 0u then
                  yield x ]

    if lit.IsEmpty then -1, -1 else List.min lit, List.max lit

[<Fact>]
let ``パレットの赤の桁は、エミュレーターの口から変えられる`` () =
    let rom = Array.zeroCreate<byte> (16 + 0x4000 + 0x2000)
    Array.blit "NES\x1A"B 0 rom 0 4
    rom.[4] <- 1uy
    rom.[5] <- 1uy

    match NesEmulator.LoadRomBytes rom with
    | Error e -> failwith $"{e}"
    | Ok emu ->
        let order = emu :> ISystemPaletteOrder
        order.RedInLowByte |> should equal false
        order.RedInLowByte <- true
        (NesMachine.ppuBus emu.Machine).RedInLowByte |> should equal true

[<RomFact(Demo); Trait("Category", "Rom")>]
let ``nmi_sync の demo_ntsc は、手で描いた線の左端がスプライトの線とそろう`` () =
    match NesEmulator.LoadRom(TestRomPaths.rom Demo) with
    | Error e -> failwith $"{e}"
    | Ok loaded ->
        let emu = loaded :> IEmulator

        for _ in 1..300 do
            emu.RunFrame()

        let lefts =
            [ for _ in 1..20 do
                  emu.RunFrame()
                  edges emu.FrameBuffer 119 |> should equal (80, 103)
                  edges emu.FrameBuffer 120 |> should equal (96, 103)
                  edges emu.FrameBuffer 122 |> should equal (96, 103)
                  edges emu.FrameBuffer 123 |> should equal (80, 103)
                  let left, right = edges emu.FrameBuffer 121
                  right |> should equal 103
                  yield left ]

        lefts
        |> List.pairwise
        |> List.forall (fun (a, b) -> set [ a; b ] = set [ 80; 81 ])
        |> should equal true
