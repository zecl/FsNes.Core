module FsNes.Core.Tests.Unit.Ppu.PpuTintTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// $2001 の白黒（bit 0）と色の強調（bit 5〜7）。
// 出典: https://www.nesdev.org/wiki/PPU_registers 、https://www.nesdev.org/wiki/NTSC_video

let private bus () : PpuBus =
    let chr = Array.zeroCreate<byte> 0x2000

    for row in 0..7 do
        chr.[row] <- 0xFFuy

    let b = PpuBus(chr, Horizontal)
    b.Write(0x3F00us, 0x21uy)
    b.Write(0x3F01us, 0x16uy)
    b.Write(0x3F11us, 0x2Auy)
    b

let private lineStart (mask: byte) : PpuState =
    let ppu = PpuState.create ()
    Array.fill ppu.Oam 0 256 0xFFuy
    ppu.Scanline <- 10
    ppu.Mask <- mask
    ppu

let private runTo (dot: int) (ppu: PpuState) (b: PpuBus) : unit =
    while ppu.Cycle < dot do
        Ppu.stepMany ppu b (min (dot - ppu.Cycle) (PpuTiming.dotsUntilEvent ppu))
        |> ignore

let private pixel (ppu: PpuState) (x: int) : uint32 = ppu.FrameBuffer.[10 * 256 + x]

let private plain (index: int) : uint32 = Palette.nesColors.[index]

let private tinted (bits: int) (index: int) : uint32 =
    (Palette.tinted false Palette.nesColors).[bits * 64 + index]

[<Fact>]
let ``白黒は色の番号と $30 の AND を取る`` () =
    let b = bus ()
    let ppu = lineStart 0x01uy
    runTo 256 ppu b
    pixel ppu 0 |> should equal (plain 0x20)
    pixel ppu 255 |> should equal (plain 0x20)

[<Fact>]
let ``白黒は背景とスプライトの両方に掛かる`` () =
    let b = bus ()
    let ppu = lineStart 0x1Fuy
    ppu.Oam.[0] <- 9uy
    ppu.Oam.[1] <- 0uy
    ppu.Oam.[2] <- 0uy
    ppu.Oam.[3] <- 100uy
    runTo 256 ppu b
    pixel ppu 99 |> should equal (plain 0x10)
    pixel ppu 100 |> should equal (plain 0x20)
    pixel ppu 108 |> should equal (plain 0x10)

[<Theory>]
[<InlineData(0x20uy, 1)>]
[<InlineData(0x40uy, 2)>]
[<InlineData(0x80uy, 4)>]
[<InlineData(0xE0uy, 7)>]
let ``強調の 3 bit は、その行の色を引く表を選ぶ`` (mask: byte, bits: int) =
    let b = bus ()
    let ppu = lineStart mask
    runTo 256 ppu b
    pixel ppu 128 |> should equal (tinted bits 0x21)
    pixel ppu 128 |> should not' (equal (plain 0x21))

[<Theory>]
[<InlineData(0, 0xFFFFFFFFu)>]
[<InlineData(1, 0xFFFFDBDBu)>]
[<InlineData(2, 0xFFDBFFDBu)>]
[<InlineData(4, 0xFFDBDBFFu)>]
[<InlineData(3, 0xFFDBDBBDu)>]
[<InlineData(7, 0xFFBDBDBDu)>]
let ``強調は、選ばなかった色を暗くする`` (bits: int, expected: uint32) =
    let white = Array.create 64 0xFFFFFFFFu
    (Palette.tinted false white).[bits * 64 + 0x20] |> should equal expected

[<Fact>]
let ``強調は $xE と $xF の列に効かず、$xD には効く`` () =
    let white = Array.create 64 0xFFFFFFFFu
    let t = Palette.tinted false white

    for row in [ 0x00; 0x10; 0x20; 0x30 ] do
        t.[7 * 64 + row + 0x0D] |> should equal 0xFFBDBDBDu
        t.[7 * 64 + row + 0x0E] |> should equal 0xFFFFFFFFu
        t.[7 * 64 + row + 0x0F] |> should equal 0xFFFFFFFFu

[<Fact>]
let ``赤が下の桁に入るパレットでも、強調する色は変わらない`` () =
    let swapped = Array.map Palette.toAbgr Palette.nesColors

    Palette.tinted true swapped
    |> should equal (Array.map Palette.toAbgr (Palette.tinted false Palette.nesColors))

    Palette.tinted false swapped
    |> should not' (equal (Array.map Palette.toAbgr (Palette.tinted false Palette.nesColors)))

[<Fact>]
let ``RedInLowByte を変えると、次の行から表が変わる`` () =
    let b = bus ()
    b.Palette <- Array.map Palette.toAbgr Palette.nesColors
    let first = lineStart 0x20uy
    runTo 256 first b
    b.RedInLowByte <- true
    let second = lineStart 0x20uy
    runTo 256 second b
    pixel second 0 |> should equal (Palette.toAbgr (tinted 1 0x21))
    pixel first 0 |> should not' (equal (pixel second 0))

[<Fact>]
let ``パレットを差し替えると、強調の表も作り直す`` () =
    let b = bus ()
    let first = lineStart 0x20uy
    runTo 256 first b
    b.Palette <- Palette.rgbPpu
    let second = lineStart 0x20uy
    runTo 256 second b
    pixel second 0 |> should equal (Palette.tinted false Palette.rgbPpu).[64 + 0x21]

[<Fact>]
let ``1 行ごとに白黒と強調を切り替えても、行の途中で絵を取り始めても、色の番号から引き直した画と同じ`` () =
    let rng = System.Random 2001
    let chr = Array.zeroCreate<byte> 0x2000
    rng.NextBytes chr

    let build (colors: uint32[]) =
        let b = PpuBus(chr, Horizontal)
        b.Palette <- colors
        b

    let shown = build Palette.nesColors
    let indexes = build (Array.init 64 uint32)
    let ppu = PpuState.create ()
    let plainPpu = PpuState.create ()

    let writeBoth (address: int) (value: byte) =
        shown.Write(uint16 address, value)
        indexes.Write(uint16 address, value)

    for address in 0x2000..0x23FF do
        writeBoth address (byte (rng.Next 256))

    for i in 0..255 do
        let value = byte (rng.Next 256)
        ppu.Oam.[i] <- value
        plainPpu.Oam.[i] <- value

    let table = Palette.tinted false Palette.nesColors
    let seen = System.Collections.Generic.HashSet<byte>()

    for frame in 0..3 do
        for i in 0..31 do
            writeBoth (0x3F00 + i) (byte (rng.Next 64))

        for line in 0..239 do
            let tint = byte (rng.Next 8 <<< 5) ||| byte (rng.Next 2)
            let split = if rng.Next 3 = 0 then rng.Next(1, 31) else 0

            for state, bus, mask in [ ppu, shown, 0x1Euy ||| tint; plainPpu, indexes, 0x1Euy ] do
                state.Scanline <- line
                state.Cycle <- 0
                state.Mask <- mask

                if split > 0 then
                    runTo (split * 8) state bus
                    PpuBackground.catchUpFetch state bus split |> ignore

                runTo 256 state bus

            seen.Add tint |> ignore
            let keep = if tint &&& 1uy <> 0uy then 0x30 else 0x3F

            for x in 0..255 do
                let at = line * 256 + x

                let want = table.[int (tint >>> 5) * 64 + (int plainPpu.FrameBuffer.[at] &&& keep)]

                if ppu.FrameBuffer.[at] <> want then
                    failwithf "frame=%d line=%d x=%d tint=%02X" frame line x tint

    seen.Count |> should equal 16

[<Fact>]
let ``行の途中で切り替えると、書いたドットの 2 つ前から色が変わる`` () =
    let b = bus ()
    let ppu = lineStart 0x00uy
    runTo 100 ppu b
    PpuRegisters.writeMask ppu 0x01uy |> ignore
    runTo 150 ppu b
    PpuRegisters.writeMask ppu 0x80uy |> ignore
    runTo 256 ppu b
    pixel ppu 97 |> should equal (plain 0x21)
    pixel ppu 98 |> should equal (plain 0x20)
    pixel ppu 147 |> should equal (plain 0x20)
    pixel ppu 148 |> should equal (tinted 4 0x21)
    pixel ppu 255 |> should equal (tinted 4 0x21)

[<Fact>]
let ``行の終わりに戻しても、途中の切り替えは残る`` () =
    let b = bus ()
    let ppu = lineStart 0x00uy
    runTo 100 ppu b
    PpuRegisters.writeMask ppu 0x01uy |> ignore
    runTo 110 ppu b
    PpuRegisters.writeMask ppu 0x00uy |> ignore
    runTo 256 ppu b
    pixel ppu 97 |> should equal (plain 0x21)
    pixel ppu 98 |> should equal (plain 0x20)
    pixel ppu 107 |> should equal (plain 0x20)
    pixel ppu 108 |> should equal (plain 0x21)

[<Theory>]
[<InlineData(0x20uy, 1)>]
[<InlineData(0x40uy, 2)>]
[<InlineData(0x80uy, 4)>]
let ``途中だけ強調を掛けると、そのあいだだけ色が変わる`` (mask: byte, bits: int) =
    let b = bus ()
    let ppu = lineStart 0x00uy
    runTo 100 ppu b
    PpuRegisters.writeMask ppu mask |> ignore
    runTo 150 ppu b
    PpuRegisters.writeMask ppu 0x00uy |> ignore
    runTo 256 ppu b
    pixel ppu 97 |> should equal (plain 0x21)
    pixel ppu 98 |> should equal (tinted bits 0x21)
    pixel ppu 147 |> should equal (tinted bits 0x21)
    pixel ppu 148 |> should equal (plain 0x21)

[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(2)>]
let ``行の頭で切り替えると、行の全部に効く`` (dot: int) =
    let b = bus ()
    let ppu = lineStart 0x00uy
    runTo dot ppu b
    PpuRegisters.writeMask ppu 0x01uy |> ignore
    runTo 256 ppu b
    pixel ppu 0 |> should equal (plain 0x20)

[<Theory>]
[<InlineData(256)>]
[<InlineData(300)>]
let ``行を塗り終えたあとの切り替えは、次の行の頭から効く`` (dot: int) =
    let b = bus ()
    let ppu = lineStart 0x00uy
    runTo dot ppu b
    PpuRegisters.writeMask ppu 0x01uy |> ignore
    pixel ppu 255 |> should equal (plain 0x21)

    while ppu.Scanline = 10 do
        Ppu.step ppu b |> ignore

    runTo 256 ppu b
    ppu.FrameBuffer.[11 * 256] |> should equal (plain 0x20)

[<Fact>]
let ``途中の切り替えは、次の行に残らない`` () =
    let b = bus ()
    let ppu = lineStart 0x01uy
    runTo 100 ppu b
    PpuRegisters.writeMask ppu 0x00uy |> ignore
    runTo 256 ppu b

    while ppu.Scanline = 10 do
        Ppu.step ppu b |> ignore

    runTo 256 ppu b
    ppu.FrameBuffer.[11 * 256] |> should equal (plain 0x21)

[<Fact>]
let ``背景を途中まで読んだ行でも、白黒が掛かる`` () =
    let b = bus ()
    let ppu = lineStart 0x0Buy
    runTo 100 ppu b
    PpuBackground.catchUpFetch ppu b 12 |> ignore
    PpuRegisters.writeMask ppu 0x0Auy |> ignore
    runTo 256 ppu b
    pixel ppu 97 |> should equal (plain 0x10)
    pixel ppu 98 |> should equal (plain 0x16)

[<Fact>]
let ``色を変える行のあとも、パレットは元のまま`` () =
    let b = bus ()
    let ppu = lineStart 0xE1uy
    runTo 256 ppu b

    System.Object.ReferenceEquals(b.Palette, Palette.nesColors) |> should equal true

[<Fact>]
let ``画素を描かないコマでは、画を触らない`` () =
    let b = bus ()
    b.SkipPixels <- true
    let ppu = lineStart 0x19uy
    runTo 100 ppu b
    PpuRegisters.writeMask ppu 0x38uy |> ignore
    runTo 256 ppu b
    ppu.FrameBuffer |> Array.forall (fun c -> c = 0u) |> should equal true

[<Theory>]
[<InlineData(0x00uy, 0x16uy)>]
[<InlineData(0x01uy, 0x10uy)>]
let ``白黒のあいだ、$2007 で読むパレットの値も $30 の AND になる`` (mask: byte, expected: byte) =
    let b = bus ()
    let ppu = PpuState.create ()
    ppu.Scanline <- 245
    ppu.Mask <- mask
    ppu.V <- 0x3F01us
    let value, _ = PpuRegisters.readPpuData ppu b
    value |> should equal expected
    b.Read 0x3F01us |> should equal 0x16uy
