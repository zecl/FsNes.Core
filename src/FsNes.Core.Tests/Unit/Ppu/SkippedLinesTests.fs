module FsNes.Core.Tests.Unit.Ppu.SkippedLinesTests

open System
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu

let private rom (mapper: int) (chrBanks: int) (code: int list) (handler: int list) : byte[] =
    let bank = Array.zeroCreate<byte> 0x2000
    code |> List.iteri (fun i b -> bank.[i] <- byte b)
    handler |> List.iteri (fun i b -> bank.[0x1E00 + i] <- byte b)

    [ 0x00; 0xFE; 0x00; 0xE0; 0x00; 0xFE ]
    |> List.iteri (fun i b -> bank.[0x1FFA + i] <- byte b)

    let header =
        Array.append
            [| 0x4Euy
               0x45uy
               0x53uy
               0x1Auy
               2uy
               byte chrBanks
               byte ((mapper &&& 15) <<< 4) ||| 1uy
               byte (mapper &&& 0xF0) |]
            (Array.zeroCreate 8)

    let rnd = Random 5

    Array.concat
        [ header
          bank
          bank
          bank
          bank
          Array.init (chrBanks * 0x2000) (fun _ -> byte (rnd.Next 256 &&& rnd.Next 256)) ]

let private load (bytes: byte[]) : NesEmulator =
    match NesEmulator.LoadRomBytes bytes with
    | Ok e -> e
    | Error x -> failwithf "%A" x

let private write (e: NesEmulator) (address: int) (value: int) =
    NesMachine.write e.Machine (uint16 address) (byte value)

let private toPpu (e: NesEmulator) (address: int) (values: int seq) =
    write e 0x2006 (address >>> 8)
    write e 0x2006 (address &&& 0xFF)

    for v in values do
        write e 0x2007 v

let private frame (e: NesEmulator) = (e :> IEmulator).RunFrame()

let private pixels (e: NesEmulator) = (e :> IEmulator).FrameBuffer

let private step (n: int) (e: NesEmulator) =
    for _ in 1..n do
        NesMachine.stepInPlace e.Machine |> ignore

let private forgetAll (e: NesEmulator) =
    for line in 0..239 do
        (NesMachine.ppuBus e.Machine).ForgetLine line

let private stateOf (e: NesEmulator) =
    let dto = e.SaveStateDto()

    { dto with
        Ppu = { dto.Ppu with BgLine = Array.empty } }

let private fill (e: NesEmulator) =
    let rnd = Random 7
    write e 0x2000 0
    write e 0x2001 0

    for _ in 1..3 do
        frame e

    toPpu e 0 (Seq.init 0x2000 (fun _ -> rnd.Next 256 &&& rnd.Next 256))
    toPpu e 0x2000 (Seq.init 0x800 (fun _ -> rnd.Next 256))
    toPpu e 0x3F00 (Seq.init 32 (fun i -> (i * 7 + 1) &&& 0x3F))

    for i in 0..63 do
        write e 0x2003 (i * 4)

        for v in [ 0xF8; i; i &&& 0xE3; i * 4 ] do
            write e 0x2004 v

    write e 0x2003 0
    toPpu e 0 []
    write e 0x2005 0
    write e 0x2005 0

let private withLatchTiles (e: NesEmulator) =
    let rnd = Random 11

    for _ in 1..160 do
        toPpu e (0x2000 + rnd.Next 0x800) [ 0xFD + rnd.Next 2 ]

    toPpu e 0 []
    write e 0x2005 0
    write e 0x2005 0

let private withLatchSprites (e: NesEmulator) =
    let rnd = Random 13

    for i in 0..11 do
        write e 0x2003 (i * 20)

        for v in [ rnd.Next 220; 0xFC + rnd.Next 4; rnd.Next 256 &&& 0xE3; rnd.Next 256 ] do
            write e 0x2004 v

    write e 0x2003 0

let private still () : NesEmulator =
    let e = load (rom 0 0 [ 0x78; 0x4C; 0x01; 0xE0 ] [ 0x40 ])
    fill e
    write e 0x2001 0x1E

    for _ in 1..3 do
        frame e

    while (NesMachine.ppu e.Machine).Scanline < 241 do
        step 1 e

    e

let private atTop (e: NesEmulator) : PpuState * PpuBus =
    let state, bus = NesMachine.ppu e.Machine, NesMachine.ppuBus e.Machine

    while state.Scanline <> 0 || state.Cycle <> 0 do
        Ppu.step state bus |> ignore

    state, bus

let private Mark = 0x12345678u

let private undrawn (state: PpuState) (bus: PpuBus) (limit: int) : int list =
    let first = state.Scanline
    Array.fill state.FrameBuffer 0 state.FrameBuffer.Length Mark
    let n = Ppu.runPlainLines state bus limit

    [ for line in first .. first + n - 1 do
          if state.FrameBuffer.[line * 256 + 100] = Mark then
              line ]

let private skip (e: NesEmulator) (limit: int) : int =
    let state, bus = atTop e
    undrawn state bus limit |> List.length

[<Fact>]
let ``同じ行が続けば 239 行目の手前まで飛ばす`` () = Assert.Equal(239, skip (still ()) 1000)

[<Fact>]
let ``頼まれた行数より多くは飛ばさない`` () = Assert.Equal(17, skip (still ()) 17)

[<Fact>]
let ``どの行数を飛ばしても、1 行ずつ描いたのと同じ状態になる`` () =
    for limit in [ 1; 2; 7; 8; 9; 100; 238; 239 ] do
        let skipped, drawn = still (), still ()

        for e in [ skipped; drawn ] do
            (snd (atTop e)).SuppressA12 <- true

        let state, bus = atTop skipped
        Assert.Equal(limit, Ppu.runPlainLines state bus limit)
        let state, bus = atTop drawn

        for _ in 1..limit do
            Ppu.finishVisibleLine state bus

        Assert.Equal(stateOf drawn, stateOf skipped)
        Assert.Equal<uint32[]>(pixels drawn, pixels skipped)

let private stops: (string * int * (NesEmulator -> unit)) list =
    [ "背景なし", 0, (fun e -> (NesMachine.ppu e.Machine).Mask <- 0x16uy)
      "色の強調", 0, (fun e -> (NesMachine.ppu e.Machine).Mask <- 0x3Euy)
      "行の途中で変えたマスク", 0, (fun e -> (NesMachine.ppu e.Machine).TintedTo <- 9)
      "行の途中で変えた背景の色", 0, (fun e -> (NesMachine.ppu e.Machine).BackdropTo <- 9)
      "読みかけの行", 0, (fun e -> (NesMachine.ppu e.Machine).BgFetchTile <- 0)
      "OamAddr", 0, (fun e -> (NesMachine.ppu e.Machine).OamAddr <- 4uy)
      "描きかけのスプライト", 0, (fun e -> (NesMachine.ppu e.Machine).SprHeld.[PpuState.HeldInUse] <- 1uy)
      "始めたスプライト", 0, (fun e -> (NesMachine.ppu e.Machine).SprHeld.[PpuState.HeldStarted] <- 1uy)
      "まだ立っていない溢れの旗",
      0,
      (fun e ->
          let s = NesMachine.ppu e.Machine
          s.OamCrowded <- true
          s.Status <- s.Status &&& ~~~PpuState.SpriteOverflow)
      "立ち終わった溢れの旗",
      239,
      (fun e ->
          let s = NesMachine.ppu e.Machine
          s.OamCrowded <- true
          s.Status <- s.Status ||| PpuState.SpriteOverflow)
      "忘れた行", 238, (fun e -> (NesMachine.ppuBus e.Machine).ForgetLine 60)
      "横ずれ", 0, (fun e -> (NesMachine.ppu e.Machine).X <- 3uy)
      "左 8 点", 0, (fun e -> (NesMachine.ppu e.Machine).Mask <- 0x1Cuy)
      "模様の表", 0, (fun e -> (NesMachine.ppu e.Machine).Ctrl <- 0x10uy)
      "縦の番地", 0, (fun e -> (NesMachine.ppu e.Machine).V <- 0x0020us)
      "色", 0, (fun e -> (NesMachine.ppuBus e.Machine).Write(0x3F05us, 0x2Auy) |> ignore)
      "タイル", 231, (fun e -> (NesMachine.ppuBus e.Machine).Write(0x2145us, 0x99uy) |> ignore)
      "画素を書かないコマ", 0, (fun e -> NesMachine.setSkipPixels e.Machine true)
      "行の控え", 0, (fun e -> (NesMachine.ppuBus e.Machine).CaptureLines <- true)
      "A12 を隠さない", 0, (fun e -> (NesMachine.ppuBus e.Machine).SuppressDuringRender <- false)
      "行を見張る", 0, (fun e -> (NesMachine.ppuBus e.Machine).OnScanline <- ignore)
      "番地を見張る", 0, (fun e -> (NesMachine.ppuBus e.Machine).OnNametableFetch <- ignore)
      "表の置き場所", 0, (fun e -> (NesMachine.ppuBus e.Machine).SetNtSources [| 0; 0; 1; 1 |])
      "いまと同じ面を指す表", 239, (fun e -> (NesMachine.ppuBus e.Machine).SetNtSources [| -1; -2; -1; -2 |])
      "拡張の画", 0, (fun e -> (NesMachine.ppuBus e.Machine).SetExGraphics(true, Array.zeroCreate 1024)) ]

[<Fact>]
let ``飛ばせる行だけを飛ばす`` () =
    let wrong =
        [ for name, expected, change in stops do
              let e = still ()
              atTop e |> ignore
              change e
              let n = skip e 1000

              if n <> expected then
                  $"{name}: {expected} のはずが {n}" ]

    Assert.Empty wrong

[<Fact>]
let ``画面の配列が替わったら飛ばさない`` () =
    let state, bus = atTop (still ())

    let other =
        { state with
            FrameBuffer = Array.copy state.FrameBuffer }

    Assert.Equal(0, Ppu.runPlainLines other bus 1000)

let private drawnOnce (e: NesEmulator) : unit =
    let state, bus = atTop e
    Ppu.runPlainLines state bus 1000 |> ignore

    while state.Scanline < 241 do
        Ppu.step state bus |> ignore

let private latched (mapper: int) : NesEmulator =
    let e = load (rom mapper 4 [ 0x78; 0x4C; 0x01; 0xE0 ] [ 0x40 ])
    fill e
    withLatchTiles e

    for i in 0..3 do
        write e (0xB000 + i * 0x1000) (i + 1)

    write e 0x2001 0x1E

    for _ in 1..3 do
        frame e

    drawnOnce e
    e

[<Theory>]
[<InlineData 9>]
[<InlineData 10>]
let ``絵を切り替えるタイルのある行も、前のコマと同じなら飛ばす`` (mapper: int) =
    let wrong =
        [ for name, expected, change in
              [ "変えない", 239, ignore
                "見えているバンク", 45, (fun e -> write e 0xB000 6)
                "切り替えた先のバンク", 24, (fun e -> write e 0xC000 6)
                "ほかの表のバンク", 239, (fun e -> write e 0xD000 6)
                "番地を見張る", 0, (fun e -> (NesMachine.ppuBus e.Machine).OnAddress <- ignore) ] do
              let e = latched mapper
              change e
              let n = skip e 1000

              if n <> expected then
                  $"{name}: {expected} のはずが {n}"

              let shown =
                  [ for slow in [ false; true ] do
                        let e = latched mapper
                        change e

                        if slow then
                            (NesMachine.ppuBus e.Machine).OnAddress <- ignore

                        drawnOnce e
                        Array.copy (pixels e) ]

              if shown[0] <> shown[1] then
                  $"{name}: 画が違う" ]

    Assert.Empty wrong

[<Fact>]
let ``絵を切り替えるスプライトのいる行の手前で止まる`` () =
    for tile, top, expected in [ 0xFE, 59, 60; 0xFD, 0, 1; 0xFB, 59, 239; 0xFE, 0xF0, 239 ] do
        let e = latched 9
        write e 0x2003 12

        for v in [ top; tile; 0; 40 ] do
            write e 0x2004 v

        write e 0x2003 0
        drawnOnce e
        let state, bus = atTop e
        Assert.Equal(expected, Ppu.runPlainLines state bus 1000)

let private delay (rnd: Random) : int list =
    [ 0xA0
      rnd.Next(1, 5)
      0xA2
      rnd.Next(1, 256)
      0xCA
      0xD0
      0xFD
      0x88
      0xD0
      0xF8 ]

let private store (value: int) (address: int) : int list =
    [ 0xA9; value; 0x8D; address &&& 0xFF; address >>> 8 ]

let private keep (from: int) (at: int) : int list =
    [ 0xAD; from &&& 0xFF; from >>> 8; 0x8D; at; 0x03 ]

let private bankWrites (mapper: int) (a: int) (b: int) : int list =
    match mapper with
    | 4
    | 48
    | 118 -> store (a % 6) 0x8000 @ store (b % 32) 0x8001
    | 5 -> store (b % 4) (0x5120 + a % 8)
    | 9
    | 10 -> store (b % 8) (0xB000 + (a % 4) * 0x1000)
    | 19 -> store (if a % 3 = 0 then b % 32 else 0xE0 + b % 2) (0xC000 + (a % 4) * 0x800)
    | 24 when a % 2 = 0 -> store ([ 0x20; 0x21; 0x24; 0x28; 0x30; 0x31; 0x34; 0x38 ].[b % 8]) 0xB003
    | 24 -> store (b % 32) (0xE000 + a % 4)
    | 68 when a % 2 = 0 -> store ((b % 4) ||| (b &&& 0x10)) 0xE000
    | 68 -> store (b % 32) (0xC000 + (a % 4 / 2) * 0x1000)
    | 95 -> store (a % 6) 0x8000 @ store (b % 64) 0x8001
    | 207 -> store b (0x7EF0 + a % 2)
    | 96 -> store (b % 8) 0x8000
    | 3 -> store (b % 4) 0x8000
    | _ -> []

let private action (rnd: Random) (mapper: int) (at: int) : int list =
    let a, b = rnd.Next 256, rnd.Next 256

    match rnd.Next 16 with
    | 0
    | 1 -> keep 0x2002 at
    | 2 -> store a 0x2005 @ store b 0x2005
    | 3 -> store (a &&& 0x3F) 0x2006 @ store b 0x2006
    | 4 -> store (a &&& 0x1F) 0x2001 @ store 0x1E 0x2001
    | 5 -> store a 0x2001 @ delay rnd @ store 0x1E 0x2001
    | 6 -> store (a &&& 0x3B) 0x2000
    | 7 -> store a 0x2007
    | 8 -> keep 0x2007 at
    | 9 -> store a 0x2003 @ store b 0x2004
    | 10 -> store 0 0x2003
    | 11 -> [ 0xA5; 0x10; 0x8D; 0x05; 0x20; 0x8D; 0x05; 0x20 ]
    | 12
    | 13 -> bankWrites mapper a b
    | 14 -> keep 0x4017 at
    | _ -> []

let private program (seed: int) (mapper: int) : int list =
    let rnd = Random seed

    let init =
        match mapper with
        | 4
        | 118 -> store 30 0xC000 @ store 0 0xC001 @ store 0 0xE001
        | 48 -> store (30 ^^^ 0xFF) 0xC000 @ store 0 0xC001 @ store 0 0xC002
        | 5 -> store 90 0x5203 @ store 0x80 0x5204
        | _ -> []

    let head = store 0x40 0x4017 @ store 0 0x0011 @ init @ [ 0x58 ]
    let loop = 0xE000 + List.length head
    let vblank = [ 0x2C; 0x02; 0x20; 0x10; 0xFB ]

    let quiet = seed % 3 = 0
    let ctrl = [ 0x08; 0x10; 0x28; 0x30 ].[seed % 4]

    let top =
        vblank
        @ [ 0xE6; 0x10 ]
        @ store 0 0x2003
        @ store 0x1E 0x2001
        @ store 0 0x2006
        @ store 0 0x2006
        @ store ctrl 0x2000
        @ store 0 0x2005
        @ store 0 0x2005

    let body =
        [ for i in 1 .. rnd.Next(2, 9) do
              yield! delay rnd

              if not quiet || i % 3 = 0 then
                  yield! action rnd mapper i ]

    head @ top @ body @ [ 0x4C; loop &&& 0xFF; loop >>> 8 ]

let private handler (mapper: int) : int list =
    [ 0x48; 0xE6; 0x11; 0x86; 0x12; 0x84; 0x13 ]
    @ (match mapper with
       | 4
       | 118 -> store 0 0xE000 @ store 0 0xE001
       | 48 -> store 0 0xC003 @ store 0 0xC002
       | 5 -> [ 0xAD; 0x04; 0x52 ]
       | _ -> [])
    @ [ 0x68; 0x40 ]

let private running (seed: int) (mapper: int) (chrBanks: int) : NesEmulator =
    let e = load (rom mapper chrBanks (program seed mapper) (handler mapper))
    fill e

    if mapper = 9 || mapper = 10 then
        withLatchTiles e

        if seed % 2 = 0 then
            withLatchSprites e

    NesMachine.setZapper 100 (seed * 7 % 240) false e.Machine |> ignore
    e

let private slowOf (e: NesEmulator) =
    NesMachine.setPpuCatchUp false e.Machine
    e.IdleSkip <- false
    let bus = NesMachine.ppuBus e.Machine

    if bus.FollowsLatch then
        bus.OnAddress <- ignore

let private sameAsSlow (mapper: int) (ctrl: int) (set: NesEmulator -> unit) (name: string) =
    let kept, slow = latched mapper, latched mapper

    for e in [ kept; slow ] do
        write e 0x2001 0
        toPpu e 0x2000 (Seq.replicate 0x3C0 0x31)
        toPpu e 0x2400 (Seq.replicate 0x3C0 0x31)
        set e
        toPpu e 0 []
        write e 0x2000 ctrl
        write e 0x2005 0
        write e 0x2005 0
        write e 0x2001 0x1E

    slowOf slow

    for f in 1..4 do
        forgetAll slow
        frame kept
        frame slow
        Assert.True((pixels kept = pixels slow), $"{name} の {f} コマ目の画")
        Assert.True((stateOf kept = stateOf slow), $"{name} の {f} コマ目の状態")

[<Theory>]
[<InlineData 9>]
[<InlineData 10>]
let ``画面の右の外で読む 33 枚目のタイルでも、絵を切り替える`` (mapper: int) =
    for row in 0..29 do
        sameAsSlow
            mapper
            0
            (fun e ->
                toPpu e (0x2400 + row * 32) [ 0xFE ]

                if row > 4 then
                    toPpu e (0x2400 + (row - 4) * 32) [ 0xFD ])
            $"{row} 段目"

[<Theory>]
[<InlineData 9>]
[<InlineData 10>]
let ``絵を切り替えるスプライトのあとの行も、1 枚ずつ描いた画に一致する`` (mapper: int) =
    for ctrl in [ 0x00; 0x08; 0x10; 0x18; 0x20 ] do
        for tile in 0xFC..0xFF do
            for top in [ 0; 59; 150 ] do
                sameAsSlow
                    mapper
                    ctrl
                    (fun e ->
                        write e 0x2003 12

                        for v in [ top; tile; 0; 40; top + 40; tile ^^^ 3; 1; 90; top + 20; 0x35; 2; 60 ] do
                            write e 0x2004 v

                        write e 0x2003 0)
                    $"{ctrl:X2} の {tile:X2} の {top} 行目"

[<Theory>]
[<InlineData(0, 0)>]
[<InlineData(0, 1)>]
[<InlineData(3, 4)>]
[<InlineData(4, 4)>]
[<InlineData(4, 0)>]
[<InlineData(48, 4)>]
[<InlineData(118, 4)>]
[<InlineData(5, 4)>]
[<InlineData(9, 4)>]
[<InlineData(10, 4)>]
[<InlineData(96, 0)>]
[<InlineData(19, 4)>]
[<InlineData(24, 4)>]
[<InlineData(68, 4)>]
[<InlineData(95, 4)>]
[<InlineData(207, 4)>]
let ``コマの途中で読み書きするプログラムも、1 ドットずつ描いた画と状態に一致する`` (mapper: int, chrBanks: int) =
    let mutable irqs = 0

    for seed in 1..24 do
        let kept, slow = running seed mapper chrBanks, running seed mapper chrBanks
        slowOf slow

        if List.contains mapper [ 19; 24; 68; 95; 118; 207 ] then
            (NesMachine.ppuBus slow.Machine).OnNametableFetch <- ignore

        let rnd = Random seed

        for f in 1..24 do
            let hide = f > 6 && rnd.Next 5 = 0

            for e in [ kept; slow ] do
                NesMachine.setSkipPixels e.Machine hide

            forgetAll slow
            frame kept
            frame slow

            if not hide then
                Assert.True((pixels kept = pixels slow), $"{mapper} の {seed} の {f} コマ目の画")

            Assert.True((stateOf kept = stateOf slow), $"{mapper} の {seed} の {f} コマ目の状態")
            irqs <- irqs + int (NesMachine.ram slow.Machine).[0x11]

    Assert.Equal(List.contains mapper [ 4; 5; 48; 118 ], irqs > 0)

[<Theory>]
[<InlineData 4>]
[<InlineData 48>]
[<InlineData 118>]
let ``A12 で数えるマッパーは、どこからまとめて進めても 1 サイクルずつと同じ時刻に IRQ が立つ`` (mapper: int) =
    let mutable long, pendings = 0, 0

    for seed in 1..60 do
        let rnd = Random seed

        let ready () =
            let e = load (rom mapper 4 [ 0x78; 0x4C; 0x01; 0xE0 ] [ 0x40 ])
            fill e
            e

        let batched, slow = ready (), ready ()

        let both (address: int) (value: int) =
            for e in [ batched; slow ] do
                write e address value

        let latch = [ 0; 1; 7; 30; 200 ].[seed % 5]
        both 0xC000 (if mapper = 48 then latch ^^^ 0xFF else latch)
        both 0xC001 0
        both 0x2001 0x1E

        for n in 1..400 do
            match rnd.Next 24 with
            | 0 -> both 0x2000 ([ 0x00; 0x08; 0x10; 0x18; 0x20; 0x28; 0x30; 0x38 ].[rnd.Next 8])
            | 1 -> both 0x2001 ([ 0x00; 0x08; 0x10; 0x18; 0x1E ].[rnd.Next 5])
            | 2 -> both 0x2001 0x1E
            | 3 ->
                both 0x2006 (rnd.Next 0x20)
                both 0x2006 (rnd.Next 256)
            | 4 -> both 0x2007 (rnd.Next 256)
            | 5 -> both (if mapper = 48 then 0xC003 else 0xE000) 0
            | 6
            | 7 -> both (if mapper = 48 then 0xC002 else 0xE001) 0
            | 8 ->
                both 0x8000 (rnd.Next 6)
                both 0x8001 (rnd.Next 32)
            | _ -> ()

            let partsOf (e: NesEmulator) =
                NesMachine.sync e.Machine,
                NesMachine.ppu e.Machine,
                NesMachine.ppuBus e.Machine,
                NesMachine.mmc3Irq e.Machine

            let sync, ppu, bus, irq = partsOf batched
            let quiet = Bus.CpuPpuSync.quietCycles sync ppu irq Int32.MaxValue
            let cycles = max 1 (min quiet (rnd.Next 20000))
            Bus.CpuPpuSync.catchUp sync ppu bus irq cycles
            let sync', ppu', bus', irq' = partsOf slow

            for _ in 1..cycles do
                Bus.CpuPpuSync.tickCpuCycle sync' ppu' bus' irq'

            let at = $"{mapper} の {seed} の {n} 回目、{cycles} サイクル"
            Assert.True((irq.FullSnapshot() = irq'.FullSnapshot()), $"{at}: {irq.FullSnapshot()} {irq'.FullSnapshot()}")
            Assert.True((sync = sync'), at)
            Assert.Equal(struct (ppu'.Scanline, ppu'.Cycle, ppu'.V), struct (ppu.Scanline, ppu.Cycle, ppu.V))
            Assert.True((ppu'.FrameBuffer = ppu.FrameBuffer), at)
            long <- max long cycles

            if irq.Pending then
                pendings <- pendings + 1

                if rnd.Next 3 = 0 then
                    both (if mapper = 48 then 0xC003 else 0xE000) 0

    Assert.True(long > 1000 && pendings > 100, $"いちばん長い区間 {long}、IRQ が立っていた回数 {pendings}")

[<Theory>]
[<InlineData(0, 0)>]
[<InlineData(4, 4)>]
[<InlineData(48, 4)>]
[<InlineData(5, 4)>]
[<InlineData(9, 4)>]
[<InlineData(10, 4)>]
let ``コマの途中のセーブから続けても、1 ドットずつ描いた画と状態に一致する`` (mapper: int, chrBanks: int) =
    for seed in 1..24 do
        let rnd = Random(seed * 31)
        let kept, slow = running seed mapper chrBanks, running seed mapper chrBanks
        slowOf slow

        for f in 1..12 do
            let n = rnd.Next 6000

            for e in [ kept; slow ] do
                frame e
                step n e

            if f % 2 = 0 then
                kept.LoadStateDto(kept.SaveStateDto())
            else
                (kept :> ISaveState).LoadState((kept :> ISaveState).SaveState())

            let other = running seed mapper chrBanks
            frame other
            other.LoadStateDto(kept.SaveStateDto())

            forgetAll slow
            frame kept
            frame slow
            forgetAll slow
            frame kept
            frame slow
            frame other
            frame other
            Assert.True((pixels kept = pixels slow), $"{mapper} の {seed} の {f} 回目の画")
            Assert.True((pixels other = pixels slow), $"{mapper} の {seed} の {f} 回目の、読み込んだ機械の画")
            Assert.True((stateOf kept = stateOf slow), $"{mapper} の {seed} の {f} 回目の状態")
            Assert.True((stateOf other = stateOf slow), $"{mapper} の {seed} の {f} 回目の、読み込んだ機械の状態")

let private put (e: NesEmulator) (sprite: int) (bytes: int list) =
    write e 0x2003 (sprite * 4)

    for v in bytes do
        write e 0x2004 v

    write e 0x2003 0

let private toVBlank (batched: bool) (e: NesEmulator) =
    let sync, ppu, bus, irq =
        NesMachine.sync e.Machine, NesMachine.ppu e.Machine, NesMachine.ppuBus e.Machine, NesMachine.mmc3Irq e.Machine

    while ppu.Scanline <> 241 do
        let cycles =
            if batched then
                Bus.CpuPpuSync.quietCycles sync ppu irq Int32.MaxValue
            else
                1

        Bus.CpuPpuSync.catchUp sync ppu bus irq cycles

let private withSprite (sprite: int) : NesEmulator =
    let e = still ()
    write e 0x2000 0x08
    put e sprite [ 59; 5; 1; 40 ]

    for _ in 1..3 do
        frame e

    toVBlank true e
    e

let private rows (from: int) (upTo: int) = [ from..upTo ]

let private spriteChanges: (string * int * int list * (NesEmulator -> unit)) list =
    let ppu (e: NesEmulator) = NesMachine.ppu e.Machine
    let bus (e: NesEmulator) = NesMachine.ppuBus e.Machine

    [ "変えない", 3, [], ignore
      "横の位置", 3, rows 60 67, (fun e -> put e 3 [ 59; 5; 1; 41 ])
      "絵の番号", 3, rows 60 67, (fun e -> put e 3 [ 59; 6; 1; 40 ])
      "向き", 3, rows 60 67, (fun e -> put e 3 [ 59; 5; 0x41; 40 ])
      "同じ値の書き直し", 3, [], (fun e -> put e 3 [ 59; 5; 1; 40 ])
      "ほかのスプライトの横の位置", 3, [], (fun e -> put e 9 [ 0xF8; 9; 9; 200 ])
      "描く前に変えて戻した",
      3,
      [],
      (fun e ->
          put e 3 [ 59; 5; 1; 41 ]
          (bus e).LookSprites(ppu e)
          put e 3 [ 59; 5; 1; 40 ])
      "消して点け直したマスク",
      3,
      [],
      (fun e ->
          write e 0x2001 0
          write e 0x2001 0x1E)
      "スプライトを消したマスク", 3, rows 60 67, (fun e -> write e 0x2001 0x0E)
      "スプライトの左 8 点", 3, rows 60 67, (fun e -> write e 0x2001 0x1A)
      "背の高いスプライト", 3, rows 60 67, (fun e -> write e 0x2000 0x28)
      "スプライトの模様の表", 3, rows 60 67, (fun e -> write e 0x2000 0)
      "DMA で動かした",
      3,
      rows 60 67,
      (fun e ->
          (ppu e).Oam |> Array.iteri (fun i v -> write e (0x200 + i) (int v))
          write e (0x200 + 15) 41
          write e 0x4014 2)
      "まとめて写した",
      3,
      rows 60 67,
      (fun e ->
          let oam = Array.copy (ppu e).Oam
          oam.[15] <- 41uy
          PpuRegisters.writeOamBlock (ppu e) oam 0 256)
      "スプライト側のバンク", 3, rows 60 67, (fun e -> (bus e).ChrBanksBuffer.[4] <- 0x400)
      "忘れたスプライトの行", 3, [ 62 ], (fun e -> (bus e).ForgetLine 62)
      "当たる前のスプライト 0", 0, [ 60 ], (fun e -> (ppu e).Status <- 0uy) ]

[<Fact>]
let ``スプライトのいる行も、前のコマと同じなら飛ばし、違う行だけ描く`` () =
    let wrong =
        [ for name, sprite, expected, change in spriteChanges do
              let e = withSprite sprite
              change e
              let state, bus = atTop e

              if name.StartsWith "当たる" then
                  state.Status <- 0uy

              let skipped = undrawn state bus 1000
              let drawn = List.except skipped [ 0..238 ]

              if drawn <> expected then
                  let show (lines: int list) = String.Join(",", lines)
                  $"{name}: {show expected} のはずが {show drawn}" ]

    Assert.True(List.isEmpty wrong, String.Join("\n", wrong))

[<Fact>]
let ``当たったあとのスプライト 0 の行は飛ばす`` () =
    let state, bus = atTop (withSprite 0)
    state.Status <- state.Status ||| PpuState.SpriteZeroHit
    Assert.Equal(239, undrawn state bus 1000 |> List.length)

[<Fact>]
let ``OAM の写しで消えたスプライトの行も描き直す`` () =
    let state, bus = atTop (withSprite 3)
    state.SprHeld.[77] <- 1uy
    PpuSprites.smearOam state
    Ppu.finishVisibleLine state bus
    let skipped = undrawn state bus 1000
    Assert.Equal<int list>(rows 60 67, List.except skipped [ 1..238 ])

[<Fact>]
let ``OAM の写しで、同じ行のスプライトが入れ替わっても描き直す`` () =
    let e = withSprite 3
    put e 1 [ 59; 9; 2; 120 ]
    frame e
    toVBlank true e
    let state, bus = atTop e
    state.SprHeld.[77] <- 1uy
    PpuSprites.smearOam state
    Ppu.finishVisibleLine state bus
    let skipped = undrawn state bus 1000
    Assert.Equal<int list>(rows 60 67, List.except skipped [ 1..238 ])

let private placeChanges: (string * int list * (NesEmulator -> unit)) list =
    [ "ほかの番号へ移した",
      [],
      (fun e ->
          put e 3 [ 0xF8 ]
          put e 40 [ 59; 5; 1; 40 ])
      "すぐ上の行に足した", [], (fun e -> put e 9 [ 51; 9; 2; 120 ])
      "同じ行の後ろの番号に足した", rows 60 67, (fun e -> put e 40 [ 59; 9; 2; 120 ])
      "途中の行から足した", rows 64 67, (fun e -> put e 40 [ 63; 9; 2; 120 ])
      "消した", rows 60 67, (fun e -> put e 3 [ 0xF8 ]) ]

[<Fact>]
let ``縦の位置や番号が変わっても、前からスプライトのいた行は、出るスプライトが違うときだけ描き直す`` () =
    let wrong =
        [ for name, expected, change in placeChanges do
              let e = withSprite 3
              change e
              let state, bus = atTop e
              Ppu.finishVisibleLine state bus
              let drawn = List.except (undrawn state bus 1000) (rows 60 67)

              if drawn <> expected then
                  $"{name}: %A{expected} のはずが %A{drawn}" ]

    Assert.True(List.isEmpty wrong, String.Join("\n", wrong))

[<Fact>]
let ``重なったスプライトの番号だけが入れ替わっても描き直す`` () =
    let e = withSprite 3
    put e 5 [ 59; 9; 2; 43 ]
    frame e
    toVBlank true e
    put e 3 [ 59; 9; 2; 43 ]
    put e 5 [ 59; 5; 1; 40 ]
    let state, bus = atTop e
    Assert.Equal<int list>(rows 60 67, List.except (undrawn state bus 1000) [ 0..238 ])

[<Fact>]
let ``9 枚目より後ろのスプライトだけが変わったら描き直さない`` () =
    let e = withSprite 3

    for i in 10..18 do
        put e i [ 59; 9; 2; i * 12 ]

    frame e
    toVBlank true e
    put e 18 [ 59; 7; 1; 9 ]
    let state, bus = atTop e
    state.Status <- state.Status ||| PpuState.SpriteOverflow
    Assert.Equal<int list>([], List.except (undrawn state bus 1000) [ 0..238 ])
    toVBlank true e
    put e 16 [ 59; 7; 1; 9 ]
    let state, bus = atTop e
    state.Status <- state.Status ||| PpuState.SpriteOverflow
    Assert.Equal<int list>(rows 60 67, List.except (undrawn state bus 1000) [ 0..238 ])

[<Fact>]
let ``同じ行に集めたスプライトの番号を入れ替えながら進めても、毎回ぜんぶ描き直した画と状態に一致する`` () =
    for seed in 1..20 do
        let rnd = Random seed
        let kept, slow = still (), still ()
        slowOf slow
        write kept 0x2000 (if seed % 2 = 0 then 0x20 else 0x08)
        write slow 0x2000 (if seed % 2 = 0 then 0x20 else 0x08)

        let sprites =
            [| for i in 0..15 -> [ 60 + rnd.Next 12; rnd.Next 256; rnd.Next 256; 30 + rnd.Next 40 ] |]

        for f in 1..30 do
            match rnd.Next 4 with
            | 0 -> rnd.Shuffle sprites
            | 1 ->
                let i = rnd.Next 15
                let held = sprites.[i]
                sprites.[i] <- sprites.[i + 1]
                sprites.[i + 1] <- held
            | 2 -> sprites.[rnd.Next 16] <- [ 60 + rnd.Next 12; rnd.Next 256; rnd.Next 256; 30 + rnd.Next 40 ]
            | _ -> ()

            for e in [ kept; slow ] do
                sprites |> Array.iteri (fun i s -> put e (i * 3) s)

            forgetAll slow
            frame kept
            frame slow
            toVBlank true kept
            toVBlank false slow
            Assert.True((pixels kept = pixels slow), $"{seed} の {f} コマ目の画")
            Assert.True((stateOf kept = stateOf slow), $"{seed} の {f} コマ目の状態")

[<Fact>]
let ``背を低くして横にずらしてから戻しても、ずらした画を残さない`` () =
    let e = withSprite 3

    for ctrl, scroll in [ 0x28, 0; 0x08, 3 ] do
        write e 0x2000 ctrl
        write e 0x2005 scroll
        write e 0x2005 0
        frame e
        toVBlank true e

    write e 0x2005 0
    write e 0x2005 0
    let state, bus = atTop e
    Assert.Equal<int list>([], undrawn state bus 1000)

[<Fact>]
let ``全部のスプライトが 1 コマ消えて同じ所に戻っても、毎回描き直した画に一致する`` () =
    let kept, slow = withSprite 3, withSprite 3
    slowOf slow

    for f in 1..8 do
        for e in [ kept; slow ] do
            put e 3 [ (if f % 2 = 1 then 0xF8 else 59); 5; 1; 40 ]

        forgetAll slow
        frame kept
        frame slow
        toVBlank true kept
        toVBlank false slow
        Assert.True((pixels kept = pixels slow), $"{f} コマ目の画")

let private drawRowsTwice (e: NesEmulator) : uint32[] =
    let state, bus = atTop e
    let top = state.V
    Assert.Equal(60, Ppu.runPlainLines state bus 60)
    state.V <- top
    Assert.Equal(179, Ppu.runPlainLines state bus 1000)
    Array.copy state.FrameBuffer

let private changedRows (a: uint32[]) (b: uint32[]) : int list =
    [ for line in 0..238 do
          if a.[line * 256 .. line * 256 + 255] <> b.[line * 256 .. line * 256 + 255] then
              line ]

[<Fact>]
let ``同じ背景の行が 2 回出る画面でも、絵を書き換えたスプライトを描き直す`` () =
    let kept, slow = withSprite 3, withSprite 3

    let draw () =
        forgetAll slow
        drawRowsTwice kept, drawRowsTwice slow

    draw () |> ignore
    let _, before = draw ()

    for e in [ kept; slow ] do
        toVBlank true e
        toPpu e 0x1050 (Seq.replicate 16 0xFF)
        toPpu e 0 []
        write e 0x2005 0
        write e 0x2005 0

    let skipped, drawn = draw ()
    Assert.Equal<int list>(rows 60 67, changedRows before drawn)
    Assert.Equal<int list>([], changedRows drawn skipped)

let private rewrite (e: NesEmulator) (address: int) (count: int) =
    let bus = NesMachine.ppuBus e.Machine

    for a in address .. address + count - 1 do
        bus.Write(uint16 a, bus.Peek(uint16 a) ^^^ 0xFFuy)

[<Fact>]
let ``背景もスプライトも使わない表の絵を書き換えても、どの行も描き直さない`` () =
    let e = withSprite 3
    write e 0x2000 0

    for _ in 1..3 do
        frame e

    toVBlank true e
    rewrite e 0x1000 0x1000
    let state, bus = atTop e
    Assert.Equal(239, undrawn state bus 1000 |> List.length)

[<Fact>]
let ``背景の使う絵が、どの 1 KB のどの段で変わっても、丸ごと替わっても描き直す`` () =
    let changes: (string * (PpuBus -> unit)) list =
        [ for page in 0..3 do
              for slice in 0..7 do
                  yield
                      $"{page} 番目の 1 KB の {slice} 段目",
                      (fun bus ->
                          for a in page * 0x400 + slice .. 8 .. page * 0x400 + 0x3FF do
                              bus.Write(uint16 a, bus.Peek(uint16 a) ^^^ 0xFFuy))

          yield "読み込み", (fun bus -> bus.LoadChr(bus.SnapshotChr() |> Array.map (fun b -> b ^^^ 0xFFuy)))
          yield "隠した絵", (fun bus -> bus.ChrProtected <- true) ]

    for shift in [ 0; 0x200 ] do
        for name, change in changes do
            let kept, slow = still (), still ()

            for e in [ kept; slow ] do
                (NesMachine.ppuBus e.Machine).SetChrBanks(Array.init 8 (fun i -> i * 0x400 + shift))

            let draw () =
                forgetAll slow
                drawnOnce kept
                drawnOnce slow

            draw ()
            let before = Array.copy (pixels slow)
            change (NesMachine.ppuBus kept.Machine)
            change (NesMachine.ppuBus slow.Machine)
            draw ()
            Assert.False((before = pixels slow), $"{name}、ずれ {shift}: 画が変わっていない")
            Assert.True((pixels kept = pixels slow), $"{name}、ずれ {shift}: 古い画が残った")

[<Fact>]
let ``スプライトの使う絵を書き換えたら、大きさと表がどれでも描き直す`` () =
    for ctrl, tile, address in
        [ 0x10, 5, 0x0050
          0x08, 5, 0x1050
          0x20, 4, 0x0040
          0x20, 5, 0x1040
          0x38, 4, 0x0050
          0x28, 5, 0x1050 ] do
        let e = withSprite 3
        write e 0x2000 ctrl
        put e 3 [ 59; tile; 1; 40 ]

        for _ in 1..3 do
            frame e

        toVBlank true e
        rewrite e address 16
        let state, bus = atTop e
        let drawn = List.except (undrawn state bus 1000) [ 0..238 ]

        let top =
            if ctrl &&& 0x20 <> 0 && address &&& 0x10 <> 0 then
                68
            else
                60

        Assert.Empty(Set.difference (Set(rows top (top + 7))) (Set drawn))

let private withBank (ctrl: int) (tile: int) (slot: int) : PpuState * PpuBus =
    let e = withSprite 3
    write e 0x2000 ctrl
    put e 3 [ 59; tile; 1; 40 ]

    for _ in 1..3 do
        frame e

    toVBlank true e
    let state, bus = atTop e
    let banks = bus.SnapshotChrBanks()
    banks.[slot] <- (banks.[slot] + 0x800) % 0x2000
    bus.SetChrBanks banks
    state, bus

[<Theory>]
[<InlineData(0x00, 4)>]
[<InlineData(0x00, 7)>]
[<InlineData(0x18, 0)>]
[<InlineData(0x18, 3)>]
let ``スプライトも背景も使わない表のバンクが替わっても、どの行も描き直さない`` (ctrl: int, slot: int) =
    let state, bus = withBank ctrl 5 slot
    Assert.Equal(239, undrawn state bus 1000 |> List.length)

[<Fact>]
let ``スプライトの使う表のバンクが替わったら、大きさと表がどれでも描き直す`` () =
    for ctrl, tile, slot in
        [ for quarter in 0..3 do
              yield 0x10, quarter * 64 + 5, quarter
              yield 0x08, quarter * 64 + 5, 4 + quarter
              yield 0x20, quarter * 64 + 4, quarter
              yield 0x20, quarter * 64 + 5, 4 + quarter
              yield 0x38, quarter * 64 + 4, quarter
              yield 0x28, quarter * 64 + 5, 4 + quarter ] do
        let state, bus = withBank ctrl tile slot
        let drawn = List.except (undrawn state bus 1000) [ 0..238 ]
        Assert.Empty(Set.difference (Set(rows 60 67)) (Set drawn))

[<Fact>]
let ``スプライトを動かしながら進めても、毎回ぜんぶ描き直した画と状態に一致する`` () =
    let mutable hits = 0

    for seed in 1..40 do
        let rnd = Random seed
        let kept, slow = still (), still ()
        slowOf slow

        let both (act: NesEmulator -> unit) =
            act kept
            act slow

        for i in 0..11 do
            let bytes = [ rnd.Next 240; rnd.Next 256; rnd.Next 256; rnd.Next 256 ]
            both (fun e -> put e i bytes)

        let hidden = Collections.Generic.Queue<byte[]>()

        for f in 1..40 do
            let i, v = rnd.Next 12, rnd.Next 256

            if hidden.Count > 0 then
                let oam = hidden.Dequeue()
                both (fun e -> put e 0 [ for b in oam -> int b ])

            match rnd.Next 20 with
            | 0
            | 1 -> both (fun e -> put e i [ v; i; v; i * 20 ])
            | 2 ->
                both (fun e ->
                    write e 0x2003 (i * 4 + 3)
                    write e 0x2004 v
                    write e 0x2003 0)
            | 3 -> both (fun e -> write e 0x2000 ([ 0; 0x08; 0x20; 0x28 ].[v &&& 3]))
            | 4 -> both (fun e -> write e 0x2001 ([ 0x1E; 0x1A; 0x0E; 0x16; 0x18 ].[v % 5]))
            | 5 ->
                both (fun e ->
                    write e 0x2001 0
                    toPpu e (v * 16 + i) [ v ]
                    toPpu e 0 []
                    write e 0x2005 0
                    write e 0x2005 0
                    write e 0x2001 0x1E)
            | 6 ->
                both (fun e ->
                    toPpu e (0x3F10 + (v &&& 15)) [ v &&& 0x3F ]
                    toPpu e 0 []
                    write e 0x2005 0
                    write e 0x2005 0)
            | 7 ->
                both (fun e ->
                    write e 0x2005 (v &&& 15)
                    write e 0x2005 0)
            | 8 -> both (fun e -> e.LoadStateDto(e.SaveStateDto()) |> ignore)
            | 9
            | 10 ->
                hidden.Enqueue (NesMachine.ppu kept.Machine).Oam.[0..47]

                both (fun e ->
                    for n in 0..11 do
                        put e n [ 0xF8 ])
            | _ -> ()

            let hide = f > 3 && rnd.Next 8 = 0

            both (fun e -> NesMachine.setSkipPixels e.Machine hide)
            forgetAll slow
            both frame
            toVBlank true kept
            toVBlank false slow

            if not hide then
                Assert.True((pixels kept = pixels slow), $"{seed} の {f} コマ目の画")

            Assert.True((stateOf kept = stateOf slow), $"{seed} の {f} コマ目の状態")

            if (NesMachine.ppu slow.Machine).Status &&& PpuState.SpriteZeroHit <> 0uy then
                hits <- hits + 1

    Assert.True(hits > 100, $"スプライト 0 が当たったコマ {hits}")
