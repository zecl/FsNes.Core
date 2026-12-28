module FsNes.Core.Tests.Integration.Emulator.PpuCatchUpTests

open System.IO
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

let private ppuSuites =
    set
        [ "ppu_vbl_nmi"
          "vbl_nmi_timing"
          "sprite_hit_tests"
          "sprite_overflow_tests"
          "ppu_open_bus"
          "ppu_read_buffer"
          "blargg_ppu_tests_2005"
          "oam_read"
          "oam_stress"
          "cpu_interrupts_v2"
          "mmc3_test"
          "mmc3_irq_tests" ]

let private suiteOf (path: string) : string =
    Path.GetRelativePath(TestRomPaths.romsDir (), path).Split([| '/'; '\\' |]).[0]

let private framesFor (path: string) : int =
    if ppuSuites.Contains(suiteOf path) then 60 else 10

let private load (path: string) (deferred: bool) : NesEmulator =
    match NesEmulator.LoadRom path with
    | Ok emu ->
        NesMachine.setPpuCatchUp deferred emu.Machine
        emu
    | Error e -> failwith $"{path}: {e}"

let private regs (emu: NesEmulator) : string =
    let cpu = NesMachine.cpu emu.Machine
    $"A={cpu.A} X={cpu.X} Y={cpu.Y} P={cpu.P} SP={cpu.SP} PC={cpu.PC} cyc={cpu.Cycles}"

let private stepBoth (n: int) (slow: NesEmulator) (fast: NesEmulator) : unit =
    for _ in 1..n do
        NesMachine.stepInPlace slow.Machine |> ignore
        NesMachine.stepInPlace fast.Machine |> ignore

let private compare (path: string) : string option =
    let slow = load path false
    let fast = load path true
    let frames = framesFor path
    let mutable diff = None
    let mutable f = 0

    while diff.IsNone && f < frames do
        (slow :> IEmulator).RunFrame()
        (fast :> IEmulator).RunFrame()
        f <- f + 1

        let r1, r2 = regs slow, regs fast
        let p1, p2 = (slow :> IEmulator).DrainAudio(), (fast :> IEmulator).DrainAudio()

        if r1 <> r2 then
            diff <- Some $"{f} フレーム目の CPU: {r1} / {r2}"
        elif p1 <> p2 then
            diff <- Some $"{f} フレーム目の音: {p1.Length} / {p2.Length} 標本"
        elif (slow :> IEmulator).FrameBuffer <> (fast :> IEmulator).FrameBuffer then
            diff <- Some $"{f} フレーム目の画面"
        elif f % 10 = 0 || f = frames then
            stepBoth (1 + (f * 997) % 3000) slow fast

            if regs slow <> regs fast then
                diff <- Some $"{f} フレーム目の途中の CPU: {regs slow} / {regs fast}"
            elif (slow :> ISaveState).SaveState() <> (fast :> ISaveState).SaveState() then
                diff <- Some $"{f} フレーム目の途中のセーブステート"

    diff |> Option.map (fun d -> $"{Path.GetFileName path}: {d}")

[<RomFact("nestest.nes"); Trait("Category", "Rom")>]
let ``PPU を追いつき方式で進めても、全 ROM で毎フレームの状態とフレームの途中のセーブステートが毎サイクルの道と一致する`` () =
    let roms =
        Directory.GetFiles(TestRomPaths.romsDir (), "*.nes", SearchOption.AllDirectories)
        |> Array.sort

    Assert.True(roms.Length > 0, "ROM が 1 本も無い")

    let diffs = roms |> Array.choose compare

    Assert.True(diffs.Length = 0, String.concat "\n" diffs)

[<RomFact("nestest.nes"); Trait("Category", "Rom")>]
let ``フレームの途中で画素の描き込みを切り替えても、画面が毎サイクルの道と一致する`` () =
    let path = Path.Combine(TestRomPaths.romsDir (), "nestest.nes")

    for steps in [ 500; 1500; 3000; 6000; 9000 ] do
        let slow = load path false
        let fast = load path true
        NesMachine.setSkipPixels slow.Machine true
        NesMachine.setSkipPixels fast.Machine true

        for _ in 1..30 do
            (slow :> IEmulator).RunFrame()
            (fast :> IEmulator).RunFrame()

        stepBoth steps slow fast
        NesMachine.setSkipPixels slow.Machine false
        NesMachine.setSkipPixels fast.Machine false
        (slow :> IEmulator).RunFrame()
        (fast :> IEmulator).RunFrame()

        Assert.True((slow :> IEmulator).FrameBuffer = (fast :> IEmulator).FrameBuffer, $"{steps} 命令目で切り替え")

[<RomFact("nestest.nes"); Trait("Category", "Rom")>]
let ``MMC3 も追いつき方式に入る`` () =
    let roms =
        Directory.GetFiles(TestRomPaths.romsDir (), "*.nes", SearchOption.AllDirectories)

    let deferred =
        roms
        |> Array.map (fun p ->
            let emu = load p true
            suiteOf p, not (Mapper.Mapper.observesPpu (NesMachine.mapper emu.Machine)))

    Assert.Contains(deferred, fun (suite, on) -> suite = "mmc3_test" && on)
    Assert.Contains(deferred, fun (suite, on) -> suite = "ppu_vbl_nmi" && on)

let private latchRom (mapper: int) : byte[] =
    let prg = Array.zeroCreate<byte> 0x8000

    let code =
        [| 0x78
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
           0x20
           0x8D
           0x06
           0x20
           0xA9
           0x00
           0x8D
           0x06
           0x20
           0xA2
           0x00
           0xA0
           0x04
           0x8E
           0x07
           0x20
           0xE8
           0xD0
           0xFA
           0x88
           0xD0
           0xF7
           0xA9
           0x3F
           0x8D
           0x06
           0x20
           0xA9
           0x00
           0x8D
           0x06
           0x20
           0xA2
           0x00
           0x8E
           0x07
           0x20
           0xE8
           0xE0
           0x20
           0xD0
           0xF8
           0xA9
           0x10
           0x8D
           0x00
           0x20
           0xA9
           0x1E
           0x8D
           0x01
           0x20
           0xE8
           0x8E
           0x00
           0xB0
           0x8E
           0x00
           0xC0
           0x8A
           0x0A
           0x8D
           0x00
           0xD0
           0x8D
           0x00
           0xE0
           0x4C
           0x40
           0xE0 |]

    code |> Array.iteri (fun i b -> prg.[0x6000 + i] <- byte b)

    [| 0x00uy; 0xE0uy; 0x00uy; 0xE0uy; 0x00uy; 0xE0uy |]
    |> Array.iteri (fun i b -> prg.[0x7FFA + i] <- b)

    let chr = Array.init 0x8000 (fun i -> byte ((uint32 i * 2654435761u) >>> 13))

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           2uy
           4uy
           byte ((mapper &&& 0x0F) <<< 4)
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    Array.concat [ header; prg; chr ]

[<Theory>]
[<InlineData(9)>]
[<InlineData(10)>]
let ``ラッチで CHR を替える機械で、描画中にバンクを書き続けても、PPU を追いつき方式で進めた画面とセーブが毎サイクルの道と一致する`` (mapper: int) =
    let load (deferred: bool) =
        match NesEmulator.LoadRomBytes(latchRom mapper) with
        | Ok emu ->
            NesMachine.setPpuCatchUp deferred emu.Machine
            emu
        | Error e -> failwith $"{e}"

    let slow = load false
    let fast = load true
    Assert.True(NesMachine.ppuDeferred fast.Machine, "追いつき方式になっていない")

    for f in 1..6 do
        (slow :> IEmulator).RunFrame()
        (fast :> IEmulator).RunFrame()
        Assert.True((slow :> IEmulator).FrameBuffer = (fast :> IEmulator).FrameBuffer, $"{f} フレーム目の画面")
        stepBoth (1 + (f * 997) % 3000) slow fast
        Assert.Equal(regs slow, regs fast)
        Assert.True((slow :> ISaveState).SaveState() = (fast :> ISaveState).SaveState(), $"{f} フレーム目の途中のセーブステート")

let private scanlineIrqRom (poll: bool) : byte[] =
    let setup =
        [ 0x78
          0xA9
          0x40
          0x8D
          0x17
          0x40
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
          0x20
          0x8D
          0x06
          0x20
          0xA9
          0x00
          0x8D
          0x06
          0x20
          0xA2
          0x00
          0xA0
          0x04
          0x8E
          0x07
          0x20
          0xE8
          0xD0
          0xFA
          0x88
          0xD0
          0xF7
          0xA9
          0x3F
          0x8D
          0x06
          0x20
          0xA9
          0x00
          0x8D
          0x06
          0x20
          0xA2
          0x00
          0x8E
          0x07
          0x20
          0xE8
          0xE0
          0x20
          0xD0
          0xF8
          0xA9
          0x10
          0x8D
          0x00
          0x20
          0xA9
          0x1E
          0x8D
          0x01
          0x20
          0xA9
          0x40
          0x8D
          0x03
          0x52
          0xA9
          0x80
          0x8D
          0x04
          0x52
          0xA0
          0x00
          (if poll then 0xEA else 0x58) ]

    let loopAt = 0xE000 + setup.Length

    let mainLoop =
        if poll then
            [ 0xAD
              0x04
              0x52
              0x99
              0x00
              0x02
              0xC8
              0xE6
              0x00
              0x4C
              loopAt &&& 0xFF
              loopAt >>> 8 ]
        else
            [ 0xE8; 0xE6; 0x00; 0x4C; loopAt &&& 0xFF; loopAt >>> 8 ]

    let irqAt = loopAt + mainLoop.Length

    let handler =
        [ 0x48
          0xAD
          0x04
          0x52
          0x99
          0x00
          0x02
          0xC8
          0xA5
          0x10
          0x18
          0x69
          0x17
          0x85
          0x10
          0x29
          0x7F
          0x18
          0x69
          0x10
          0x8D
          0x03
          0x52
          0x8D
          0x24
          0x51
          0x68
          0x40 ]

    let prg = Array.zeroCreate<byte> 0x8000

    setup @ mainLoop @ handler |> List.iteri (fun i b -> prg.[0x6000 + i] <- byte b)

    [| 0x00; 0xE0; 0x00; 0xE0; irqAt &&& 0xFF; irqAt >>> 8 |]
    |> Array.iteri (fun i b -> prg.[0x7FFA + i] <- byte b)

    let chr = Array.init 0x8000 (fun i -> byte ((uint32 i * 2654435761u) >>> 13))

    let header =
        Array.append [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 4uy; 0x50uy |] (Array.zeroCreate 9)

    Array.concat [ header; prg; chr ]

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``MMC5 のスキャンライン IRQ と $5204 の読みが、PPU を追いつき方式で進めても毎サイクルの道と一致する`` (poll: bool) =
    let load (deferred: bool) =
        match NesEmulator.LoadRomBytes(scanlineIrqRom poll) with
        | Ok emu ->
            NesMachine.setPpuCatchUp deferred emu.Machine
            emu
        | Error e -> failwith $"{e}"

    let slow = load false
    let fast = load true
    Assert.True(NesMachine.ppuDeferred fast.Machine, "追いつき方式になっていない")

    for f in 1..8 do
        (slow :> IEmulator).RunFrame()
        (fast :> IEmulator).RunFrame()
        Assert.True((slow :> IEmulator).FrameBuffer = (fast :> IEmulator).FrameBuffer, $"{f} フレーム目の画面")
        Assert.True(NesMachine.ram slow.Machine = NesMachine.ram fast.Machine, $"{f} フレーム目の RAM")
        stepBoth (1 + (f * 997) % 3000) slow fast
        Assert.Equal(regs slow, regs fast)
        Assert.True((slow :> ISaveState).SaveState() = (fast :> ISaveState).SaveState(), $"{f} フレーム目の途中のセーブステート")
