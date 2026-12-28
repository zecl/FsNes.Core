module FsNes.Core.Tests.Unit.Ppu.KeptLinesTests

open System
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu

let private romWith (chrBanks: int) : byte[] =
    let prg = Array.zeroCreate<byte> 0x4000
    [ 0x78; 0xD8; 0x4C; 0x02; 0xC0 ] |> List.iteri (fun i b -> prg.[i] <- byte b)
    prg.[0x3FFC] <- 0x00uy
    prg.[0x3FFD] <- 0xC0uy

    let header =
        Array.append [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; byte chrBanks; 1uy; 0uy |] (Array.zeroCreate 8)

    Array.concat [ header; prg; Array.init (chrBanks * 0x2000) (fun i -> byte (i * 37)) ]

let private write (e: NesEmulator) (address: int) (value: int) =
    NesMachine.write e.Machine (uint16 address) (byte value)

let private toPpu (e: NesEmulator) (address: int) (values: int seq) =
    write e 0x2006 (address >>> 8)
    write e 0x2006 (address &&& 0xFF)

    for v in values do
        write e 0x2007 v

let private home (e: NesEmulator) (x: int) (y: int) (ctrl: int) =
    write e 0x2006 0
    write e 0x2006 0
    write e 0x2000 ctrl
    write e 0x2005 x
    write e 0x2005 y

let private sprite (e: NesEmulator) (index: int) (values: int list) =
    write e 0x2003 (index * 4)

    for v in values do
        write e 0x2004 v

    write e 0x2003 0

let private frame (e: NesEmulator) = (e :> IEmulator).RunFrame()

let private pixels (e: NesEmulator) = (e :> IEmulator).FrameBuffer

let private toVblank (e: NesEmulator) =
    while (NesMachine.ppu e.Machine).Scanline < 241 do
        NesMachine.stepInPlace e.Machine |> ignore

let private screen (e: NesEmulator) =
    frame e
    toVblank e

let private readyWith (chrBanks: int) : NesEmulator =
    let e =
        match NesEmulator.LoadRomBytes(romWith chrBanks) with
        | Ok e -> e
        | Error x -> failwithf "%A" x

    for _ in 1..3 do
        frame e

    let rnd = Random 7
    toPpu e 0 (Seq.init 0x2000 (fun _ -> rnd.Next 256 &&& rnd.Next 256))
    toPpu e 0x2000 (Seq.init 0x800 (fun _ -> rnd.Next 256))
    toPpu e 0x3F00 (Seq.init 32 (fun i -> (i * 7 + 1) &&& 0x3F))

    for i in 0..63 do
        sprite e i [ 0xF8; i; i &&& 0xE3; i * 4 ]

    home e 0 0 0
    write e 0x2001 0x1E
    screen e
    screen e
    e

let private ready () = readyWith 0

let private forgetAll (e: NesEmulator) =
    for line in 0..239 do
        (NesMachine.ppuBus e.Machine).ForgetLine line

[<Literal>]
let private Marked = 0x12345678u

let private mark (e: NesEmulator) =
    for line in 0..239 do
        (pixels e).[line * 256 + 100] <- Marked

let private keptLines (e: NesEmulator) : int =
    Seq.init 240 (fun line -> (pixels e).[line * 256 + 100])
    |> Seq.filter ((=) Marked)
    |> Seq.length

[<Fact>]
let ``前のコマと同じ行は塗り直さない`` () =
    let e = ready ()
    mark e
    screen e
    Assert.Equal(240, keptLines e)

[<Fact>]
let ``タイルを書き換えると、その 8 行は塗り直す`` () =
    let e = ready ()
    mark e
    toPpu e 0x2145 [ 0; 255 ]
    home e 0 0 0
    screen e

    for line in 80..87 do
        Assert.NotEqual(Marked, (pixels e).[line * 256 + 100])

[<Fact>]
let ``スプライトの乗った行だけ、次のコマも塗り直す`` () =
    let e = ready ()
    sprite e 0 [ 49; 1; 0; 60 ]
    screen e
    sprite e 0 [ 0xF8; 1; 0; 60 ]
    mark e
    screen e
    Assert.Equal(232, keptLines e)

[<Theory>]
[<InlineData 0>]
[<InlineData 1>]
let ``読み込んだあとに外から書いた画素は、次のコマで消える`` (chrBanks: int) =
    let e = readyWith chrBanks
    let saved = (e :> ISaveState).SaveState()
    screen e
    (e :> ISaveState).LoadState saved
    mark e
    screen e
    Assert.Equal(0, keptLines e)

[<Fact>]
let ``画素を書かないコマをまたいでも、ずっと描いた画と同じ`` () =
    let kept, plain = ready (), ready ()

    for n in 1..6 do
        NesMachine.setSkipPixels kept.Machine true

        for i in 1..n do
            for e in [ kept; plain ] do
                home e (n * 16 + i) 0 0
                sprite e 3 [ 20 * n; i; 0; 90 ]
                screen e

        NesMachine.setSkipPixels kept.Machine false
        screen kept
        screen plain
        Assert.True((pixels kept = pixels plain), $"{n} コマ飛ばしたあと")

let private changes: (string * (NesEmulator -> unit)) list =
    [ "横ずれ", (fun e -> home e 3 0 0)
      "横に 1 タイル", (fun e -> home e 8 0 0)
      "縦ずれ", (fun e -> home e 0 5 0)
      "模様の表", (fun e -> home e 0 0 0x10)
      "色",
      (fun e ->
          toPpu e 0x3F05 [ 0x2A ]
          home e 0 0 0)
      "背景の色",
      (fun e ->
          toPpu e 0x3F00 [ 0x16 ]
          home e 0 0 0)
      "左 8 点", (fun e -> write e 0x2001 0x1C)
      "色の強調", (fun e -> write e 0x2001 0x3E)
      "白黒", (fun e -> write e 0x2001 0x1F)
      "背景なし", (fun e -> write e 0x2001 0x16)
      "赤と青の並び", (fun e -> (e :> ISystemPaletteOrder).RedInLowByte <- true) ]

[<Fact>]
let ``変えて、戻しても、全部塗り直した画と同じ`` () =
    for name, change in changes do
        let kept, plain = ready (), ready ()

        let check (at: string) =
            forgetAll plain
            screen kept
            screen plain
            Assert.True(pixels kept = pixels plain, $"{name}: {at}")

        for e in [ kept; plain ] do
            change e

        check "変えたコマ"
        check "次のコマ"

        for e in [ kept; plain ] do
            toPpu e 0x3F00 (Seq.init 32 (fun i -> (i * 7 + 1) &&& 0x3F))
            home e 0 0 0
            write e 0x2001 0x1E

        check "戻したコマ"
        check "戻した次のコマ"

let private step (n: int) (e: NesEmulator) =
    for _ in 1..n do
        NesMachine.stepInPlace e.Machine |> ignore

let private same (kept: NesEmulator) (plain: NesEmulator) (at: string) =
    forgetAll plain
    screen kept
    screen plain
    Assert.True((pixels kept = pixels plain), at)

[<Fact>]
let ``行の途中で背景を切っても、次のコマは全部塗り直した画と同じ`` () =
    let kept, plain = ready (), ready ()

    for n in 1..60 do
        for e in [ kept; plain ] do
            frame e
            step (1000 + n) e
            write e 0x2001 0x16
            step 60 e
            write e 0x2001 0x1E
            toVblank e

        same kept plain $"{n}"

[<Fact>]
let ``行の途中で出したり消したりしても、次のコマは全部塗り直した画と同じ`` () =
    let rnd = Random 11
    let kept, plain = ready (), ready ()

    for n in 1..300 do
        let from, first, length, again =
            rnd.Next 6000, rnd.Next 32, rnd.Next 90, rnd.Next 32

        for e in [ kept; plain ] do
            frame e
            step (1000 + from) e
            write e 0x2001 first
            step length e
            write e 0x2001 again
            step (length / 3) e
            write e 0x2001 0x1E
            toVblank e

        same kept plain $"{n}"

[<Fact>]
let ``描きかけで止めたスプライトが次の行に出ても、去ったあとは全部塗り直した画と同じ`` () =
    let kept, plain = ready (), ready ()

    for n in 1..120 do
        for e in [ kept; plain ] do
            for i in 0..7 do
                sprite e i [ 60 + n % 7; 1; 0; 20 + i * 30 ]

            frame e
            step 2300 e

            while (NesMachine.ppu e.Machine).Scanline < 64 do
                step 1 e

            step (n % 40) e
            write e 0x2001 0x06
            step (n / 3) e
            write e 0x2001 0x1E
            toVblank e

            for i in 0..7 do
                sprite e i [ 0xF8; 1; 0; 0 ]

        same kept plain $"{n}"

[<Fact>]
let ``控えに無い色で描いた行は、同じ行とは数えない`` () =
    let e = ready ()
    let state, bus = NesMachine.ppu e.Machine, NesMachine.ppuBus e.Machine
    let v = 0us

    let draw (fetched: int) =
        state.V <- v
        state.BgFetchV <- v
        state.BgFetchTile <- fetched
        state.Scanline <- 50
        PpuBackground.renderScanline state bus |> ignore
        Array.sub state.FrameBuffer (50 * 256) 256

    let before = draw -1
    bus.FillBgPalette state.BgPalBuf
    Array.fill state.BgPalBuf 0 32 Marked
    Assert.Equal(256, draw 0 |> Array.filter ((=) Marked) |> Array.length)
    Assert.Equal<uint32[]>(before, draw -1)

[<Fact>]
let ``画面の配列が替わったら、同じ行とは数えない`` () =
    let bus = NesMachine.ppuBus (ready ()).Machine
    let a, b = Array.zeroCreate<uint32> 61440, Array.zeroCreate<uint32> 61440
    Assert.False(bus.KeepsLine(9, a, 9, 0, false))
    Assert.True(bus.KeepsLine(9, a, 9, 0, false))
    Assert.False(bus.KeepsLine(9, b, 9, 0, false))
    Assert.False(bus.KeepsLine(9, a, 9, 0, false))

let private randomChange (rnd: Random) (saved: byte[] ref) : NesEmulator -> unit =
    let a, b, c, d = rnd.Next 256, rnd.Next 256, rnd.Next 256, rnd.Next 256

    match rnd.Next 13 with
    | 0 -> fun e -> home e a 0 0
    | 1 -> fun e -> home e 0 (b % 240) (a &&& 0x3B)
    | 2 -> fun e -> write e 0x2001 a
    | 3 -> fun e -> write e 0x2001 (a &&& 0x1E)
    | 4
    | 5 -> fun e -> write e 0x2001 0x1E
    | 6 ->
        fun e ->
            toPpu e (0x3F00 + a % 32) [ b &&& 0x3F ]
            home e 0 0 0
    | 7 ->
        fun e ->
            toPpu e (0x2000 + (a * 4 + b % 4)) [ c ]
            home e 0 0 0
    | 8 ->
        fun e ->
            toPpu e (a * 32 + b % 32) [ c ]
            home e 0 0 0
    | 9 -> fun e -> sprite e (a % 64) [ b; c; d &&& 0xE3; a ]
    | 10 -> fun e -> sprite e (a % 64) [ 0xF8; c; 0; a ]
    | 11 -> fun e -> NesMachine.setSkipPixels e.Machine (a < 100)
    | _ when a < 128 -> fun e -> saved.Value <- (e :> ISaveState).SaveState()
    | _ ->
        fun e ->
            if saved.Value.Length > 0 then
                (e :> ISaveState).LoadState saved.Value

[<Theory>]
[<InlineData 1>]
[<InlineData 2>]
[<InlineData 3>]
[<InlineData 4>]
[<InlineData 5>]
[<InlineData 6>]
let ``コマの途中ででたらめに書き換えても、全部塗り直した画と状態に一致する`` (seed: int) =
    let rnd = Random seed
    let kept, plain = ready (), ready ()
    let saved = ref Array.empty

    for f in 1..400 do
        for _ in 1 .. max 0 (rnd.Next 5 - 2) do
            let n = rnd.Next 4000
            let change = randomChange rnd saved
            forgetAll plain
            step n kept
            step n plain

            if n % 2 = 0 then
                toVblank kept
                toVblank plain

            change kept
            change plain

        forgetAll plain
        frame kept
        frame plain
        Assert.True((pixels kept = pixels plain), $"{seed} の {f} コマ目の画")

        if f % 20 = 0 then
            Assert.True(((kept :> ISaveState).SaveState() = (plain :> ISaveState).SaveState()), $"{seed} の {f} コマ目の状態")
