[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.StatusPollSkipTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

type private Loop =
    | LdaAndHit
    | BitHit
    | BitVBlank
    | LdaVBlank
    | LdaAndVBlank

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

let private sameAsStepping (name: string) (bytes: byte[]) : unit =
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

    let laps = NesMachine.peek fast.Machine 0x12us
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
