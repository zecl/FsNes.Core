[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.InterruptBoundaryTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

type private Asm =
    | B of byte list
    | Label of string
    | Abs of byte * string
    | Rel of byte * string

let private assemble (origin: int) (items: Asm list) : byte[] =
    let size =
        function
        | B bs -> bs.Length
        | Label _ -> 0
        | Abs _ -> 3
        | Rel _ -> 2

    let labels =
        items
        |> List.fold
            (fun (pc, m) item ->
                match item with
                | Label l -> pc, Map.add l pc m
                | _ -> pc + size item, m)
            (origin, Map.empty)
        |> snd

    let out = ResizeArray<byte>()

    for item in items do
        match item with
        | B bs -> out.AddRange bs
        | Label _ -> ()
        | Abs(op, l) ->
            let a = labels.[l]
            out.AddRange [ op; byte (a &&& 0xFF); byte (a >>> 8) ]
        | Rel(op, l) ->
            let d = labels.[l] - (origin + out.Count + 2)

            if d < -128 || d > 127 then
                failwith $"分岐が届かない: {l}"

            out.AddRange [ op; byte (sbyte d) ]

    out.ToArray()

type private Scene =
    | Nmi2002
    | FrameIrq
    | DmcIrq
    | IFlagToggle
    | Mmc3A12
    | BranchOnly
    | JumpOnly
    | OamLoop
    | OamLoopMmc3

let private NmiCount = 0xF4us
let private IrqCount = 0xF6us
let private LogIndex = 0xF0uy

let private push = B [ 0x48uy; 0x8Auy; 0x48uy; 0x98uy; 0x48uy ]

let private popRti = B [ 0x68uy; 0xA8uy; 0x68uy; 0xAAuy; 0x68uy; 0x40uy ]

let private log (kind: byte) (counter: uint16) =
    let c = byte counter

    B
        [ 0x85uy
          0xFAuy
          0xBAuy
          0xA4uy
          LogIndex
          0xA9uy
          kind
          0x99uy
          0x00uy
          0x03uy
          0xBDuy
          0x05uy
          0x01uy
          0x99uy
          0x01uy
          0x03uy
          0xBDuy
          0x06uy
          0x01uy
          0x99uy
          0x02uy
          0x03uy
          0xA5uy
          0xFAuy
          0x99uy
          0x03uy
          0x03uy
          0x98uy
          0x18uy
          0x69uy
          0x04uy
          0x85uy
          LogIndex
          0xE6uy
          c
          0xD0uy
          0x02uy
          0xE6uy
          c + 1uy ]

let private sta (a: uint16) (v: byte) =
    B [ 0xA9uy; v; 0x8Duy; byte (a &&& 0xFFus); byte (a >>> 8) ]

let private oamDmaThenNops = [ 0x8Duy; 0x14uy; 0x40uy; 0xEAuy; 0xEAuy ]

let private setupAndMain (scene: Scene) : Asm list =
    match scene with
    | Nmi2002 ->
        [ sta 0x2000us 0x80uy
          Label "main"
          B [ 0x2Cuy; 0x02uy; 0x20uy ]
          Rel(0x10uy, "main")
          B [ 0xE6uy; 0xF2uy ]
          Abs(0x4Cuy, "main") ]
    | FrameIrq ->
        [ sta 0x2000us 0x80uy
          sta 0x4017us 0x00uy
          B [ 0x58uy ]
          Label "main"
          Abs(0x4Cuy, "main") ]
    | DmcIrq ->
        [ B [ 0xA9uy; 0x10uy; 0x85uy; 0xF1uy ]
          sta 0x4010us 0x8Fuy
          sta 0x4012us 0x00uy
          sta 0x4013us 0x01uy
          sta 0x4017us 0x40uy
          sta 0x4015us 0x10uy
          sta 0x2000us 0x80uy
          B [ 0x58uy ]
          Label "main"
          B [ 0xA5uy; 0xF2uy ]
          Rel(0xF0uy, "main")
          Abs(0x4Cuy, "main") ]
    | IFlagToggle ->
        [ sta 0x2000us 0x80uy
          sta 0x4017us 0x00uy
          Label "main"
          B
              [ 0x78uy
                0xA9uy
                0x00uy
                0x48uy
                0x28uy
                0xEAuy
                0x78uy
                0x58uy
                0xEAuy
                0x78uy
                0xA9uy
                0x04uy
                0x48uy
                0x28uy
                0x58uy ]
          Abs(0x4Cuy, "main") ]
    | Mmc3A12
    | OamLoopMmc3 ->
        [ sta 0x2000us 0x88uy
          sta 0x2001us 0x18uy
          sta 0xC000us 0x14uy
          sta 0xC001us 0x00uy
          sta 0xE001us 0x00uy
          sta 0x4017us 0x40uy
          B [ 0x58uy ]
          Label "main"
          B(if scene = OamLoopMmc3 then oamDmaThenNops else [])
          Abs(0x4Cuy, "main") ]
    | BranchOnly ->
        [ sta 0x2000us 0x80uy
          B [ 0xA9uy; 0x00uy ]
          Label "main"
          Rel(0xF0uy, "next")
          Label "next"
          Rel(0xF0uy, "main") ]
    | JumpOnly ->
        [ sta 0x2000us 0x80uy
          B [ 0xA9uy; 0x00uy ]
          Label "main"
          Abs(0x4Cuy, "next")
          Label "next"
          Abs(0x4Cuy, "main") ]
    | OamLoop -> [ sta 0x2000us 0x80uy; Label "main"; B oamDmaThenNops; Abs(0x4Cuy, "main") ]

let private rom (scene: Scene) : byte[] =
    let reset =
        [ Label "reset"
          B [ 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy ]
          sta 0x2000us 0x00uy
          sta 0x2001us 0x00uy ]
        @ setupAndMain scene

    let nmi =
        [ push
          B [ 0xADuy; 0x02uy; 0x20uy ]
          log 1uy NmiCount
          sta 0x4014us 0x02uy
          popRti ]

    let irq =
        [ push
          B [ 0xADuy; 0x15uy; 0x40uy ]
          log 2uy IrqCount
          B [ 0xA5uy; 0xF1uy; 0x8Duy; 0x15uy; 0x40uy ]
          B [ 0x8Duy; 0x00uy; 0xE0uy; 0x8Duy; 0x01uy; 0xE0uy ]
          popRti ]

    let bank = Array.zeroCreate<byte> 8192

    let place (at: int) (code: byte[]) =
        Array.blit code 0 bank (at - 0xE000) code.Length

    place 0xE000 (assemble 0xE000 reset)
    place 0xF000 (assemble 0xF000 nmi)
    place 0xF100 (assemble 0xF100 irq)
    place 0xFFFA [| 0x00uy; 0xF0uy; 0x00uy; 0xE0uy; 0x00uy; 0xF1uy |]

    let prgBanks, flags6 =
        match scene with
        | Mmc3A12
        | OamLoopMmc3 -> 2uy, 0x40uy
        | _ -> 1uy, 0x00uy

    let prg = Array.zeroCreate<byte> (int prgBanks * 16384)
    Array.blit bank 0 prg (prg.Length - 8192) 8192
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; prgBanks; 1uy; flags6 |]
    Array.concat [ header; Array.zeroCreate 9; prg; Array.zeroCreate 8192 ]

let private scenes =
    [ Nmi2002
      FrameIrq
      DmcIrq
      IFlagToggle
      Mmc3A12
      BranchOnly
      OamLoop
      OamLoopMmc3 ]

let private Frames = 120

let private machine (bytes: byte[]) : NesMachine =
    match NesMachine.loadRomBytes bytes with
    | Ok m -> m
    | Error e -> failwith $"{e}"

let private stepFrame (m: NesMachine) : unit =
    let target = NesMachine.frameCount m + 1UL

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

let private word (m: NesMachine) (a: uint16) : int =
    int (NesMachine.peek m a) ||| (int (NesMachine.peek m (a + 1us)) <<< 8)

let private entries (m: NesMachine) : (byte * uint16 * byte) list =
    [ for i in 0..63 ->
          let a = 0x300us + uint16 (i * 4)

          NesMachine.peek m a,
          uint16 (NesMachine.peek m (a + 1us))
          ||| (uint16 (NesMachine.peek m (a + 2us)) <<< 8),
          NesMachine.peek m (a + 3us) ]
    |> List.filter (fun (k, _, _) -> k <> 0uy)

let private latch (m: NesMachine) : string =
    let c = NesMachine.cpu m

    $"PC={c.PC:X4} P={c.P:X2} SP={c.SP:X2} cyc={c.Cycles} nmi={c.NmiPending} irq={c.IrqPending} delay={c.IrqDelay} bypass={c.IrqBypassMask} log={word m NmiCount}/{word m IrqCount}"

let private state (m: NesMachine) : byte[] = SaveState.serialize (SaveState.toDto m)

let private run (scene: Scene) (onFrame: int -> NesMachine -> NesMachine -> unit) : NesMachine =
    let bytes = rom scene
    let slow = machine bytes

    let emu =
        match NesEmulator.LoadRomBytes bytes with
        | Ok e -> e
        | Error e -> failwith $"{e}"

    let fast = emu.Machine

    for frame in 1..Frames do
        stepFrame slow
        (emu :> IEmulator).RunFrame()
        onFrame frame slow fast

    slow

let private scene (name: string) : Scene =
    scenes |> List.find (fun s -> string s = name)

[<Theory>]
[<InlineData("Nmi2002")>]
[<InlineData("FrameIrq")>]
[<InlineData("DmcIrq")>]
[<InlineData("IFlagToggle")>]
[<InlineData("Mmc3A12")>]
[<InlineData("BranchOnly")>]
[<InlineData("OamLoop")>]
[<InlineData("OamLoopMmc3")>]
let ``割り込みが入る場面で、RunFrame の道と 1 命令ずつの道がフレームごとに同じ`` (name: string) =
    let scene = scene name

    run scene (fun frame slow fast ->
        let a = latch slow
        let b = latch fast

        if a <> b then
            failwith $"{scene}: {frame} フレーム目で食い違った。1 命令ずつ [{a}] / RunFrame [{b}]"

        Assert.True((entries slow = entries fast), $"{scene}: {frame} フレーム目で割り込みの記録が食い違った")
        Assert.True((state slow = state fast), $"{scene}: {frame} フレーム目でセーブステートが食い違った")

        Assert.True(
            ((NesMachine.ppu slow).FrameBuffer = (NesMachine.ppu fast).FrameBuffer),
            $"{scene}: {frame} フレーム目の画面が食い違った"
        )

        let _, sa = NesMachine.drainAudio slow
        let _, sb = NesMachine.drainAudio fast
        Assert.True((sa = sb), $"{scene}: {frame} フレーム目の音が食い違った（{sa.Length} / {sb.Length} 個）"))
    |> ignore

[<Theory>]
[<InlineData("Nmi2002")>]
[<InlineData("FrameIrq")>]
[<InlineData("DmcIrq")>]
[<InlineData("IFlagToggle")>]
[<InlineData("Mmc3A12")>]
[<InlineData("BranchOnly")>]
[<InlineData("OamLoop")>]
[<InlineData("OamLoopMmc3")>]
let ``それぞれの場面で、狙った割り込みが実際に入っている`` (name: string) =
    let scene = scene name
    let m = run scene (fun _ _ _ -> ())
    let nmi = word m NmiCount
    let irq = word m IrqCount
    let logged = entries m

    let irqValues =
        logged
        |> List.filter (fun (k, _, _) -> k = 2uy)
        |> List.map (fun (_, _, v) -> v)

    let inCode = logged |> List.forall (fun (_, pc, _) -> pc >= 0xE000us)

    Assert.True(nmi >= Frames - 2, $"{scene}: NMI が {nmi} 回")
    Assert.True(inCode, $"{scene}: 戻り先が ROM の外を指す記録がある {logged}")

    match scene with
    | Nmi2002 ->
        Assert.Equal(0, irq)
        Assert.True(NesMachine.peek m 0xF2us > 0uy, $"{scene}: $2002 の待ちを一度も抜けていない")
    | FrameIrq
    | IFlagToggle ->
        Assert.True(irq >= Frames - 5, $"{scene}: IRQ が {irq} 回")
        Assert.True(irqValues |> List.exists (fun v -> v &&& 0x40uy <> 0uy), $"{scene}: フレーム IRQ の印が無い {irqValues}")
    | DmcIrq ->
        Assert.True(irq > Frames, $"{scene}: IRQ が {irq} 回")
        Assert.True(irqValues |> List.exists (fun v -> v &&& 0x80uy <> 0uy), $"{scene}: DMC IRQ の印が無い {irqValues}")
    | Mmc3A12
    | OamLoopMmc3 ->
        Assert.True(irq >= Frames * 5, $"{scene}: IRQ が {irq} 回")
        Assert.True(irqValues |> List.forall (fun v -> v &&& 0xC0uy = 0uy), $"{scene}: APU の IRQ が混ざった {irqValues}")
    | BranchOnly
    | JumpOnly
    | OamLoop -> Assert.Equal(0, irq)

[<Fact>]
let ``DmcIrq の場面で、DMC の読みが OAM DMA の途中に入る`` () =
    let m = machine (rom DmcIrq)
    let mutable oamWrites = -1
    let mutable inside = 0
    let mutable dmcReads = 0

    (NesMachine.busTap m)
        .TraceDma(fun kind addr _ ->
            match kind with
            | FsNes.Core.Bus.Read when addr = 0x0200us -> oamWrites <- 0
            | FsNes.Core.Bus.Write when addr = 0x2004us && oamWrites >= 0 ->
                oamWrites <- oamWrites + 1

                if oamWrites = 256 then
                    oamWrites <- -1
            | FsNes.Core.Bus.Read when addr >= 0xC000us ->
                dmcReads <- dmcReads + 1

                if oamWrites > 0 then
                    inside <- inside + 1
            | _ -> ())

    for _ in 1..Frames do
        stepFrame m

    Assert.True(dmcReads > Frames, $"DMC の読みが {dmcReads} 回")
    Assert.True(inside > 0, $"OAM DMA の途中に入った DMC の読みが {inside} 回（DMC の読みは {dmcReads} 回）")

[<Fact>]
let ``飛ぶ分岐が続いても、NMI は 2 命令より長く待たされない`` () =
    let m = machine (rom BranchOnly)
    let late = ResizeArray<int * int>()
    let mutable entered = 0

    while NesMachine.frameCount m < uint64 Frames do
        NesMachine.stepInPlace m |> ignore

        if (NesMachine.cpu m).PC = 0xF000us then
            let ppu = NesMachine.ppu m
            entered <- entered + 1

            if ppu.Scanline <> 241 || ppu.Cycle > 50 then
                late.Add(ppu.Scanline, ppu.Cycle)

    Assert.True(entered >= Frames - 2, $"NMI が {entered} 回")
    Assert.True((late.Count = 0), $"遅れて入った NMI（走査線, ドット）: {List.ofSeq late}")

let private firstNmi (scene: Scene) (lead: int) : int * int =
    let bytes = rom scene
    let offset (a: int) = 16 + a - 0xC000
    Array.fill bytes (offset (0xE000 - lead)) lead 0xEAuy
    bytes.[offset 0xFFFC] <- byte (0xE000 - lead)
    bytes.[offset 0xFFFD] <- byte ((0xE000 - lead) >>> 8)
    let m = machine bytes

    while (NesMachine.cpu m).PC <> 0xF000us do
        NesMachine.stepInPlace m |> ignore

    let ppu = NesMachine.ppu m
    ppu.Scanline, ppu.Cycle

// 飛ぶ分岐も JMP も 3 サイクル（9 ドット）なので、最初の NMI までの時刻は両方で同じ。リセットの前の NOP（2 サイクル）で、NMI が来るサイクルを 1 つずつずらす
[<Fact>]
let ``飛ぶ分岐の最後のサイクルに来た NMI だけが、次の命令のあとに入る`` () =
    let pairs = [ for lead in 0..2 -> firstNmi JumpOnly lead, firstNmi BranchOnly lead ]

    for (jumpLine, _), (branchLine, _) in pairs do
        Assert.Equal((241, 241), (jumpLine, branchLine))

    let late = pairs |> List.map (fun ((_, jump), (_, branch)) -> branch - jump)
    Assert.Equal<int list>([ 0; 0; 9 ], List.sort late)

[<Theory>]
[<InlineData("OamLoop", 1, 0xE017)>]
[<InlineData("OamLoopMmc3", 2, 0xE031)>]
let ``OAM DMA の途中に来た割り込みは、次の 1 命令のあとに入る`` (name: string, kind: int, dmaEnd: int) =
    let m = run (scene name) (fun _ _ _ -> ())

    let returns =
        entries m
        |> List.filter (fun (k, _, _) -> int k = kind)
        |> List.map (fun (_, pc, _) -> int pc)

    let afterDma = returns |> List.filter ((=) dmaEnd) |> List.length
    let afterNop = returns |> List.filter ((=) (dmaEnd + 1)) |> List.length

    Assert.True(
        (afterNop > returns.Length / 2),
        $"{name}: NOP のあとに戻る割り込みが {afterNop} 回、DMA のすぐあとが {afterDma} 回（全部で {returns.Length} 回）"
    )
