[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.StatusPollSkipTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu

type private Loop =
    | LdaAndHit
    | BitHit
    | BitVBlank
    | LdaVBlank
    | LdaAndVBlank
    // 抜けるほうの分岐と、数えるレジスタ・初めの値。Twice は 1 周に 2 回読む
    | Counted of twice: bool * count: byte * start: byte
    // 上限の数を RAM に置く形。下の桁が 0 になったときだけ上の桁を減らす
    | CellCounted of cell: int * low: byte * high: byte

let private poll (loop: Loop) (untilSet: bool) : byte[] =
    let read op tail =
        let bytes = Array.append [| op; 0x02uy; 0x20uy |] tail
        Array.append bytes [| byte (-(bytes.Length + 1)) |]

    match loop with
    | LdaAndHit -> read 0xADuy [| 0x29uy; 0x40uy; (if untilSet then 0xF0uy else 0xD0uy) |]
    | LdaAndVBlank -> read 0xADuy [| 0x29uy; 0x80uy; (if untilSet then 0xF0uy else 0xD0uy) |]
    | BitHit -> read 0x2Cuy [| (if untilSet then 0x50uy else 0x70uy) |]
    | BitVBlank -> read 0x2Cuy [| (if untilSet then 0x10uy else 0x30uy) |]
    | LdaVBlank -> read 0xADuy [| (if untilSet then 0x10uy else 0x30uy) |]
    | CellCounted(cell, low, high) ->
        let at (n: int) = [| byte n; byte (n >>> 8) |]

        Array.concat
            [ [| 0xA9uy; low; 0x8Duy |]
              at cell
              [| 0xA9uy; high; 0x8Duy |]
              at (cell + 1)
              [| 0xCEuy |]
              at cell
              [| 0xD0uy; 5uy; 0xCEuy |]
              at (cell + 1)
              [| 0xF0uy; 7uy; 0xADuy; 0x02uy; 0x20uy; 0x29uy; 0x40uy |]
              [| (if untilSet then 0xF0uy else 0xD0uy); byte -17 |] ]
    | Counted(twice, count, start) ->
        let load = if count = 0xCAuy || count = 0xE8uy then 0xA2uy else 0xA0uy
        let turn = if twice then 17 else 10

        let once (toEnd: int) =
            [| 0xADuy
               0x02uy
               0x20uy
               0x29uy
               0x40uy
               (if untilSet then 0xD0uy else 0xF0uy)
               byte (toEnd - 7) |]

        // 数え切ったら、続きを待たずに抜ける
        Array.concat
            [ [| load; start |]
              once turn
              (if twice then once (turn - 7) else [||])
              [| count; 0xD0uy; byte -turn |] ]

type private Scene =
    { Mapper: int
      Writes: (byte * int) list
      Ctrl: byte
      Attr: byte
      Chr: byte[] }

let private romIn (scene: Scene) (loop: Loop) (loopOff: int) (x: byte) (y: byte) : byte[] =
    let loopAt = 0x8000 + loopOff
    let jump = [| 0x4Cuy; byte loopAt; byte (loopAt >>> 8) |]
    let waitVBlank = [| 0x2Cuy; 0x02uy; 0x20uy; 0x10uy; 0xFBuy |]

    let store (v: byte) (addr: int) =
        [| 0xA9uy; v; 0x8Duy; byte addr; byte (addr >>> 8) |]

    let setup =
        Array.concat
            [ [| 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy |]
              store 0x40uy 0x4017
              waitVBlank
              waitVBlank
              [| 0xA2uy
                 0x00uy
                 0xA9uy
                 0xF0uy
                 0x9Duy
                 0x00uy
                 0x02uy
                 0xE8uy
                 0xD0uy
                 0xFAuy |]
              store y 0x0200
              store 0uy 0x0201
              store scene.Attr 0x0202
              store x 0x0203
              Array.concat [ for v, addr in scene.Writes -> store v addr ]
              waitVBlank
              store 0uy 0x2003
              store 2uy 0x4014
              store 0uy 0x2005
              store 0uy 0x2005
              store scene.Ctrl 0x2000
              store 0x1Euy 0x2001
              jump ]

    // 抜けた時刻を $4011 で音に残す。残さないと、遅れて抜けても次の待ちループで位相がそろって見えなくなる
    let mark = [| 0xE6uy; 0x12uy; 0xA5uy; 0x12uy; 0x8Duy; 0x11uy; 0x40uy |]

    let body = Array.concat [ poll loop false; mark; poll loop true; mark; jump ]

    Assert.True(setup.Length <= loopOff, "用意の命令がループの場所に重なった")
    let prg = Array.zeroCreate<byte> 16384
    Array.blit setup 0 prg 0 setup.Length
    Array.blit body 0 prg loopOff body.Length
    prg.[0x1000] <- 0x40uy
    Array.blit [| 0x00uy; 0x90uy; 0x00uy; 0x80uy; 0x00uy; 0x90uy |] 0 prg 0x3FFA 6

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           2uy
           byte (scene.Chr.Length / 8192)
           byte (scene.Mapper <<< 4) |]

    Array.concat [ header; Array.zeroCreate 9; prg; prg; scene.Chr ]

let private romWith (ctrl: byte) (attr: byte) (tiles: byte[]) =
    let chr = Array.create 8192 0xFFuy
    Array.blit tiles 0 chr 0 tiles.Length

    romIn
        { Mapper = 0
          Writes = []
          Ctrl = ctrl
          Attr = attr
          Chr = chr }

let private rom = romWith 0uy 0uy [||]

let private load (bytes: byte[]) : NesEmulator =
    match NesEmulator.LoadRomBytes bytes with
    | Ok e -> e
    | Error e -> failwith $"{e}"

let private stepFrame (m: NesMachine) : unit =
    let target = NesMachine.frameCount m + 1UL

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

let private state (m: NesMachine) : byte[] = SaveState.serialize (SaveState.toDto m)

let private sameFrames (name: string) (bytes: byte[]) : byte =
    let slow = (load bytes).Machine
    let fast = load bytes

    for frame in 1..40 do
        stepFrame slow
        (fast :> IEmulator).RunFrame()
        let _, a = NesMachine.drainAudio slow
        let _, b = NesMachine.drainAudio fast.Machine
        Assert.True((a = b), $"{name}: {frame} フレーム目の音が食い違った")

        Assert.True(
            ((NesMachine.ppu slow).FrameBuffer = (NesMachine.ppu fast.Machine).FrameBuffer),
            $"{name}: {frame} フレーム目の画が食い違った"
        )

        Assert.True((state slow = state fast.Machine), $"{name}: {frame} フレーム目の状態が食い違った")

    NesMachine.peek fast.Machine 0x12us

let private sameAsStepping (name: string) (bytes: byte[]) : unit =
    let laps = sameFrames name bytes
    Assert.True(laps >= 30uy, $"{name}: ループを抜けた回数が {laps}")

[<Theory>]
[<InlineData(0x100)>]
[<InlineData(0x0FA)>]
let ``$2002 を待つループを早送りしても、1 命令ずつ回したときとセーブの中身も画も同じ`` (loopOff: int) =
    for loop in [ LdaAndHit; BitHit; BitVBlank; LdaVBlank; LdaAndVBlank ] do
        for x, y in [ for i in 0..11 -> byte (i * 21), byte (i * 19) ] do
            sameAsStepping $"{loop} at {loopOff:X} x={x} y={y}" (rom loop loopOff x y)

// タイル 0 と 1 の、絵を置く行。偶数の行は下の面、奇数の行は上の面にだけ置く。背景はタイル 0 が透明になる行で当たらないので、背景用に $1000 側を使う
let private drawnRows (rows: int list) : byte[] =
    let tiles = Array.zeroCreate<byte> 32

    for row in rows do
        tiles.[row / 8 * 16 + row % 2 * 8 + row % 8] <- 0x18uy

    tiles

[<Theory>]
[<InlineData(0x10, 0x00, 5)>]
[<InlineData(0x10, 0x00, 7)>]
[<InlineData(0x10, 0x80, 6)>]
[<InlineData(0x10, 0x40, 3)>]
[<InlineData(0x30, 0x00, 13)>]
[<InlineData(0x30, 0x80, 2)>]
let ``0 番スプライトの絵が下の行にしか無くても、当たる時刻は 1 命令ずつ回したときと同じ`` (ctrl: int, attr: int, row: int) =
    for x, y in [ for i in 0..11 -> byte (i * 21), byte (i * 19) ] do
        for loop in [ LdaAndHit; BitHit ] do
            sameAsStepping
                $"{loop} ctrl={ctrl:X} attr={attr:X} row={row} x={x} y={y}"
                (romWith (byte ctrl) (byte attr) (drawnRows [ row ]) loop 0x100 x y)

[<Fact>]
let ``$2002 を待つループは、1 フレームの半分より多くを早送りする`` () =
    for loop in [ LdaAndHit; BitHit; BitVBlank; LdaVBlank; LdaAndVBlank ] do
        let emu = load (rom loop 0x100 100uy 200uy)
        let frame () = (emu :> IEmulator).RunFrame()

        for _ in 1..10 do
            frame ()

        let steps =
            [ for _ in 1..20 do
                  frame ()
                  emu.LastSteps ]
            |> List.averageBy float

        Assert.True(steps < 1000.0, $"{loop}: 1 フレームに {steps} 命令を回した")

// MMC2 と MMC4 は、タイル $FD・$FE を描くために読んだところで絵のバンクが替わる。
// 前のコマの終わりに $FE で絵の無いバンクになり、0 番の 3 行目で $FD を描くと絵のあるバンクになる
[<Theory>]
[<InlineData(9)>]
[<InlineData(10)>]
let ``待っているあいだに描いた絵で 0 番スプライトのバンクが替わっても、当たる時刻は 1 命令ずつ回したときと同じ`` (mapper: int) =
    let chr = Array.create 0x4000 0xFFuy
    Array.fill chr 0x1000 16 0uy

    for y in [ 60uy; 100uy; 150uy ] do
        let writes =
            [ y + 20uy, 0x0204
              0xFEuy, 0x0205
              0uy, 0x0206
              200uy, 0x0207
              y + 2uy, 0x0208
              0xFDuy, 0x0209
              0uy, 0x020A
              200uy, 0x020B
              0uy, 0xB000
              1uy, 0xC000
              2uy, 0xD000
              2uy, 0xE000 ]

        for x in [ 0uy; 90uy; 180uy ] do
            for loop in [ LdaAndHit; BitHit ] do
                sameAsStepping
                    $"{loop} mapper={mapper} x={x} y={y}"
                    (romIn
                        { Mapper = mapper
                          Writes = writes
                          Ctrl = 0x10uy
                          Attr = 0uy
                          Chr = chr }
                        loop
                        0x100
                        x
                        y)

[<Fact>]
let ``0 番スプライトの絵が下の行にしか無いとき、上の行のあいだも早送りする`` () =
    let steps (row: int) =
        let emu = load (romWith 0x10uy 0uy (drawnRows [ row ]) LdaAndHit 0x100 100uy 100uy)
        let frame () = (emu :> IEmulator).RunFrame()

        for _ in 1..10 do
            frame ()

        [ for _ in 1..20 do
              frame ()
              emu.LastSteps ]
        |> List.averageBy float

    // 7 行を 1 命令ずつ回すと 1 フレームに 265 命令ほど増える
    let top, bottom = steps 0, steps 7
    Assert.True(bottom - top < 60.0, $"絵が 0 行目だと {top} 命令、7 行目だと {bottom} 命令")

// 当たりの旗は VBlank のあいだ残り、プリレンダー行の頭で消える
[<Fact>]
let ``VBlank のあいだも、当たりの旗が消えるのを待つループを早送りする`` () =
    for loop, oamAddr in List.allPairs [ LdaAndHit; BitHit ] [ 0uy; 4uy ] do
        let m = (load (rom loop 0x100 100uy 100uy)).Machine

        for _ in 1..10 do
            stepFrame m

        let ppu = NesMachine.ppu m

        while ppu.Scanline <> 241 do
            NesMachine.stepInPlace m |> ignore

        ppu.OamAddr <- oamAddr

        while not (ppu.Scanline = 242 && int (NesMachine.cpu m).PC = 0x8100) do
            NesMachine.stepInPlace m |> ignore

        Assert.Equal(0x40uy, ppu.Status &&& 0xC0uy)
        let before = (NesMachine.cpu m).Cycles
        NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
        let skipped = (NesMachine.cpu m).Cycles - before
        // 242 行目から 261 行目の頭まで、約 2100 サイクル
        Assert.True(skipped >= 1900.0 && skipped <= 2160.0, $"{loop} OamAddr={oamAddr}: {skipped} サイクル飛ばした")

// 1 回目の読みが VBlank の旗を消すので、そこは飛ばさずに読ませる
[<Fact>]
let ``VBlank の旗がまだ立っているなら、当たりの旗を待つループを早送りしない`` () =
    for loop in [ LdaAndHit; BitHit ] do
        let m = (load (rom loop 0x100 100uy 100uy)).Machine

        for _ in 1..10 do
            stepFrame m

        let ppu = NesMachine.ppu m

        while not (ppu.Scanline = 242 && int (NesMachine.cpu m).PC = 0x8100) do
            NesMachine.stepInPlace m |> ignore

        ppu.Status <- ppu.Status ||| 0x80uy
        let before = (NesMachine.cpu m).Cycles
        NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
        Assert.Equal(before, (NesMachine.cpu m).Cycles)

[<Fact>]
let ``もう抜けられる旗が立っているなら、ループの頭に来ても早送りしない`` () =
    let skipped (hit: bool) : float =
        let m = (load (rom BitHit 0x100 100uy 200uy)).Machine

        for _ in 1..10 do
            stepFrame m

        let head = 0x8100 + (poll BitHit false).Length + 7

        while int (NesMachine.cpu m).PC <> head + 3 do
            NesMachine.stepInPlace m |> ignore

        // PPU に触ると追いつきが走って飛ばせる幅が 0 になる。旗は分岐の手前で立てる
        let ppu = NesMachine.ppu m

        if hit then
            ppu.Status <- ppu.Status ||| 0x40uy

        NesMachine.stepInPlace m |> ignore
        Assert.Equal(head, int (NesMachine.cpu m).PC)
        let before = (NesMachine.cpu m).Cycles
        NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
        (NesMachine.cpu m).Cycles - before

    Assert.True(skipped false > 0.0)
    Assert.Equal(0.0, skipped true)

let private crowdedRom (ctrl: byte) (sprites: int) (y: byte) (writes: (byte * int) list) (loop: Loop) : byte[] =
    let crowd = [ for i in 1..sprites -> y, 0x0200 + i * 4 ]

    romIn
        { Mapper = 0
          Writes = crowd @ writes
          Ctrl = ctrl
          Attr = 0uy
          Chr = Array.create 8192 0xFFuy }
        loop
        0x100
        100uy
        200uy

// 8 個そろったあとの PPU は、Y でなくタイル番号・属性・X まで Y とみなして読む。10 番のタイル番号を行に当てると、9 個いなくても旗が立つ
let private misread (y: byte) = [ y, 0x0229 ]

[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x20)>]
let ``同じ行にスプライトが何個並んでいても、待つループの早送りは 1 命令ずつ回したときと同じ`` (ctrl: int) =
    for sprites in [ 7; 8; 9 ] do
        for y in [ 0uy; 60uy; 231uy ] do
            for writes in [ []; misread y ] do
                for loop in [ LdaAndHit; LdaVBlank ] do
                    sameAsStepping
                        $"{loop} ctrl={ctrl:X} sprites={sprites} y={y} writes={writes}"
                        (crowdedRom (byte ctrl) sprites y writes loop)

// 20 行目の待つループの頭から 1 回だけ早送りし、着いた所を画面の頭からのドットで返す
let private skipFromLine20 (loop: Loop) (ctrl: byte) (writes: (byte * int) list) (prepare: PpuState -> unit) : int =
    let m = (load (crowdedRom ctrl 0 0uy writes loop)).Machine

    for _ in 1..10 do
        stepFrame m

    let ppu = NesMachine.ppu m
    let head = 0x8100 + (poll loop false).Length + 7

    while not ((NesMachine.ppu m).Scanline = 20 && int (NesMachine.cpu m).PC = head) do
        NesMachine.stepInPlace m |> ignore

    Assert.Equal(0uy, ppu.Status &&& 0x60uy)
    let from = ppu.Scanline * 341 + ppu.Cycle - 3 * int (NesMachine.cpu m).Cycles

    // PPU に触った直後は飛ばせる幅が 0 なので、触らずにもう 1 周する
    NesMachine.stepInPlace m |> ignore

    while int (NesMachine.cpu m).PC <> head do
        NesMachine.stepInPlace m |> ignore

    prepare ppu
    let before = (NesMachine.cpu m).Cycles
    NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
    Assert.True((NesMachine.cpu m).Cycles > before, "早送りが 1 度も走っていない")
    from + 3 * int (NesMachine.cpu m).Cycles

let private place (first: int) (ys: int list) : (byte * int) list =
    ys |> List.mapi (fun i y -> byte y, 0x0200 + (first + i) * 4)

// 早送りは 1 周の途中では止まれないので、狙った行の頭より 2 周ぶんほど手前までは許す
let private assertStopsBefore (line: int) (dot: int) : unit =
    Assert.InRange(dot, line * 341 - 70, line * 341)

[<Theory>]
[<InlineData(0x00, 7, false, false)>]
[<InlineData(0x00, 8, false, false)>]
[<InlineData(0x00, 8, true, true)>]
[<InlineData(0x00, 9, false, true)>]
[<InlineData(0x20, 8, false, false)>]
[<InlineData(0x20, 8, true, true)>]
[<InlineData(0x20, 9, false, true)>]
let ``待つループの早送りは、溢れの旗が立つ行の手前で止まり、立たない行は通り過ぎる`` (ctrl: int, sprites: int, misreads: bool, stops: bool) =
    let writes =
        place 1 (List.replicate sprites 60) @ (if misreads then misread 60uy else [])

    let dot = skipFromLine20 LdaAndHit (byte ctrl) writes ignore

    if stops then
        assertStopsBefore 60 dot
    else
        Assert.InRange(dot, 200 * 341, 202 * 341)

// 120 行目だけで 9 個そろう。上の端の 2 個と下の端の 2 個のどちらを数え落としても、止まる目安の 8 個に届かない
[<Theory>]
[<InlineData(0x00, 1)>]
[<InlineData(0x20, 1)>]
[<InlineData(0x00, 40)>]
[<InlineData(0x20, 40)>]
let ``Y がばらばらでも 33 番以降のスプライトでも、9 個そろう行の手前で止まる`` (ctrl: int, first: int) =
    let top = if ctrl = 0 then 113 else 105
    let ys = [ top; top; 114; 115; 116; 117; 118; 120; 120 ]
    assertStopsBefore 120 (skipFromLine20 LdaAndHit (byte ctrl) (place first ys) ignore)

// 119 行目は 8 個で溢れず、次の 120 行目で 9 個になる。119 行目から出ていくスプライトは無い
[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x20)>]
let ``8 個の行を通り過ぎたあと、次の行で 9 個になっても手前で止まる`` (ctrl: int) =
    let top = if ctrl = 0 then 113 else 105
    let ys = [ top; top; 114; 115; 116; 117; 118; 119; 120 ]
    assertStopsBefore 120 (skipFromLine20 LdaAndHit (byte ctrl) (place 1 ys) ignore)

// 0 番スプライトは 201 行目の右寄りで当たる
[<Fact>]
let ``待ちが終わるのと同じ行で溢れるときも、その行の手前で止まる`` () =
    let writes = (200uy, 0x0203) :: place 1 (List.replicate 9 201)
    assertStopsBefore 201 (skipFromLine20 LdaAndHit 0uy writes ignore)

[<Fact>]
let ``画面の下のほうの行で溢れるときも、その行の手前で止まる`` () =
    assertStopsBefore 235 (skipFromLine20 LdaVBlank 0uy (place 1 (List.replicate 9 235)) ignore)

[<Fact>]
let ``スプライトの索引が古いままでも、いまの OAM で溢れる行の手前で止まる`` () =
    let writes = place 1 (List.replicate 9 60)

    let forget (ppu: PpuState) =
        ppu.OamIndexFor <- Unchecked.defaultof<byte[]>
        ppu.OamCrowded <- false
        Array.fill ppu.OamNearby 0 ppu.OamNearby.Length 0uy

    assertStopsBefore 60 (skipFromLine20 LdaAndHit 0uy writes forget)

[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x20)>]
let ``スプライトが 8 個並んでも溢れない行では、待つループを早送りする`` (ctrl: int) =
    let steps (sprites: int) =
        let emu = load (crowdedRom (byte ctrl) sprites 60uy [] LdaAndHit)
        let frame () = (emu :> IEmulator).RunFrame()

        for _ in 1..10 do
            frame ()

        [ for _ in 1..20 do
              frame ()
              emu.LastSteps ]
        |> List.averageBy float

    let sparse, full = steps 1, steps 8
    Assert.True(full - sparse < 30.0, $"1 個だと {sparse} 命令、8 個だと {full} 命令")

let private countedLoops =
    [ for twice in [ false; true ] do
          for count in [ 0xCAuy; 0x88uy; 0xE8uy; 0xC8uy ] do
              for start in [ 0uy; 1uy; 2uy; 0x7Fuy; 0x80uy; 0x81uy; 0xFFuy ] -> Counted(twice, count, start) ]

[<Theory>]
[<InlineData(0x100)>]
[<InlineData(0x0F0)>]
[<InlineData(0x0E8)>]
let ``回数の上限つきで $2002 を待つループを早送りしても、1 命令ずつ回したときと同じ`` (loopOff: int) =
    for loop in countedLoops do
        for x, y in [ 0uy, 0uy; 100uy, 30uy; 250uy, 200uy; 0uy, 239uy ] do
            sameFrames $"{loop} at {loopOff:X} x={x} y={y}" (rom loop loopOff x y) |> ignore

[<Fact>]
let ``回数の上限つきで待つループは、レジスタを進めて早送りする`` () =
    for loop in countedLoops do
        match loop with
        | Counted(twice, count, 0uy) ->
            let m = (load (rom loop 0x100 100uy 200uy)).Machine

            for _ in 1..10 do
                stepFrame m

            let turn = if twice then 17 else 10
            let head = 0x8100 + turn + 2 + 7 + 2
            let cpu = NesMachine.cpu m

            while not ((NesMachine.ppu m).Scanline = 20 && int cpu.PC = head) do
                NesMachine.stepInPlace m |> ignore

            NesMachine.stepInPlace m |> ignore

            while int cpu.PC <> head do
                NesMachine.stepInPlace m |> ignore

            let x, y, before = cpu.X, cpu.Y, cpu.Cycles
            NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
            let turns = int (cpu.Cycles - before) / (if twice then 21 else 13)
            Assert.True(turns >= 20, $"{loop}: {turns} 周しか飛ばしていない")

            let moved =
                match count with
                | 0xCAuy -> x - cpu.X
                | 0x88uy -> y - cpu.Y
                | 0xE8uy -> cpu.X - x
                | _ -> cpu.Y - y

            Assert.Equal(byte turns, moved)
        | _ -> ()

let private cellCountedLoops =
    [ for low in [ 0uy; 1uy; 2uy; 0x80uy; 0xFFuy ] do
          for high in [ 1uy; 2uy; 0uy ] -> CellCounted(0x0320, low, high)
      for cell in [ 0x0720; 0x0B20; 0x1F20; 0x6320 ] -> CellCounted(cell, 0uy, 2uy) ]

[<Theory>]
[<InlineData(0x100)>]
[<InlineData(0x0F0)>]
[<InlineData(0x0EC)>]
[<InlineData(0x0E8)>]
let ``上限の数を RAM に置いて $2002 を待つループを早送りしても、1 命令ずつ回したときと同じ`` (loopOff: int) =
    for loop in cellCountedLoops do
        for x, y in [ 0uy, 0uy; 100uy, 30uy; 250uy, 200uy; 0uy, 239uy ] do
            sameFrames $"{loop} at {loopOff:X} x={x} y={y}" (rom loop loopOff x y) |> ignore

[<Fact>]
let ``上限の数を RAM に置いて待つループも、1 フレームの半分より多くを早送りする`` () =
    let emu = load (rom (CellCounted(0x0320, 0uy, 0uy)) 0x100 100uy 200uy)
    let frame () = (emu :> IEmulator).RunFrame()

    for _ in 1..10 do
        frame ()

    let steps =
        [ for _ in 1..20 do
              frame ()
              emu.LastSteps ]
        |> List.averageBy float

    Assert.True(steps < 1000.0, $"1 フレームに {steps} 命令を回した")

// 旗の下の桁は $2002 の旗でなく、PPU のバスに残った値が見える
[<Theory>]
[<InlineData(0x42)>]
[<InlineData(0x5E)>]
[<InlineData(0x1E)>]
[<InlineData(0xC0)>]
[<InlineData(0x80)>]
let ``上限つきで待つループの見る桁が違っても、1 命令ずつ回したときと同じ`` (mask: int) =
    for loop in
        [ Counted(false, 0xCAuy, 0uy)
          Counted(true, 0xC8uy, 0uy)
          CellCounted(0x0320, 0uy, 2uy) ] do
        for x, y in [ 0uy, 0uy; 100uy, 30uy; 250uy, 200uy ] do
            let bytes = rom loop 0x100 x y

            for bank in [ 16; 16 + 16384 ] do
                for i in bank + 0x100 .. bank + 0x1A0 do
                    if bytes.[i] = 0x29uy && bytes.[i + 1] = 0x40uy then
                        bytes.[i + 1] <- byte mask

            sameFrames $"{loop} mask={mask:X} x={x} y={y}" bytes |> ignore

let private atCellHead () : NesMachine =
    let loop = CellCounted(0x0320, 0uy, 0uy)
    let m = (load (rom loop 0x100 100uy 200uy)).Machine

    for _ in 1..10 do
        stepFrame m

    let head = 0x8100 + (poll loop false).Length + 7 + 10
    let cpu = NesMachine.cpu m

    while not ((NesMachine.ppu m).Scanline = 20 && int cpu.PC = head) do
        NesMachine.stepInPlace m |> ignore

    NesMachine.stepInPlace m |> ignore

    while int cpu.PC <> head do
        NesMachine.stepInPlace m |> ignore

    m

let private skipOnce (m: NesMachine) : float =
    let before = (NesMachine.cpu m).Cycles
    NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
    (NesMachine.cpu m).Cycles - before

// 数が尽きて抜けると、A には飛ばした最後の周で読んだ旗が残る
[<Fact>]
let ``RAM の上限つきで待つループを飛ばすと、A は旗を読んだあとの値になる`` () =
    let m = atCellHead ()
    let cpu = NesMachine.cpu m
    cpu.A <- 0x55uy
    Assert.True(skipOnce m > 0.0)
    Assert.Equal(0uy, cpu.A)

[<Fact>]
let ``割り込みが待っているなら、上限つきで待つループを飛ばさない`` () =
    let m = atCellHead ()
    (NesMachine.cpu m).NmiPending <- true
    Assert.Equal(0.0, skipOnce m)
