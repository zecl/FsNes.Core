[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.IdleSkipTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Cpu

type private Loop =
    | JmpSelf
    | LdaBeq
    | LdaBne

let private rom (loop: Loop) (loopOff: int) (render: bool) : byte[] =
    let loopAt = 0x8000 + loopOff
    let lo = byte (loopAt &&& 0xFF)
    let hi = byte (loopAt >>> 8)

    let flagInit, flagFromNmi, flagReset =
        match loop with
        | JmpSelf -> 0uy, 0uy, 0uy
        | LdaBeq -> 0uy, 1uy, 0uy
        | LdaBne -> 1uy, 0uy, 1uy

    let setup =
        [| 0x78uy
           0xD8uy
           0xA2uy
           0xFFuy
           0x9Auy
           0xA9uy
           flagInit
           0x85uy
           0x11uy
           0xA9uy
           0x01uy
           0x8Duy
           0x15uy
           0x40uy
           0xA9uy
           0xBFuy
           0x8Duy
           0x00uy
           0x40uy
           0xA9uy
           0x40uy
           0x8Duy
           0x02uy
           0x40uy
           0xA9uy
           0x01uy
           0x8Duy
           0x03uy
           0x40uy
           0xA9uy
           (if render then 0x1Euy else 0x00uy)
           0x8Duy
           0x01uy
           0x20uy
           0xA9uy
           0x80uy
           0x8Duy
           0x00uy
           0x20uy
           0x4Cuy
           lo
           hi |]

    let body =
        match loop with
        | JmpSelf -> [| 0x4Cuy; lo; hi |]
        | LdaBeq
        | LdaBne ->
            [| 0xA5uy
               0x11uy
               (if loop = LdaBeq then 0xF0uy else 0xD0uy)
               0xFCuy
               0xA9uy
               flagReset
               0x85uy
               0x11uy
               0xE6uy
               0x12uy
               0x4Cuy
               lo
               hi |]

    let nmi =
        [| 0x48uy
           0xE6uy
           0x10uy
           0xA5uy
           0x10uy
           0x8Duy
           0x02uy
           0x40uy
           0xA9uy
           flagFromNmi
           0x85uy
           0x11uy
           0x68uy
           0x40uy |]

    let prg = Array.zeroCreate<byte> 16384
    Array.blit setup 0 prg 0 setup.Length
    Array.blit body 0 prg loopOff body.Length
    Array.blit nmi 0 prg 0x1000 nmi.Length
    prg.[0x1100] <- 0x40uy
    Array.blit [| 0x00uy; 0x90uy; 0x00uy; 0x80uy; 0x00uy; 0x91uy |] 0 prg 0x3FFA 6
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
    Array.concat [ header; Array.zeroCreate 10; prg; Array.zeroCreate 8192 ]

let private cases =
    [ JmpSelf, 0x100
      JmpSelf, 0x0FE
      LdaBeq, 0x100
      LdaBeq, 0x0FC
      LdaBne, 0x100
      LdaBne, 0x0FC ]

let private machine (bytes: byte[]) : NesMachine =
    match NesMachine.loadRomBytes bytes with
    | Ok m -> m
    | Error e -> failwith $"{e}"

let private line (m: NesMachine) : string =
    let c = NesMachine.cpu m

    let ram =
        [ for a in 0x10us .. 0x13us -> $"{NesMachine.peek m a:X2}" ]
        |> String.concat " "

    $"PC={c.PC:X4} A={c.A:X2} X={c.X:X2} Y={c.Y:X2} P={c.P:X2} SP={c.SP:X2} cyc={c.Cycles} ram={ram}"

let private stepFrame (m: NesMachine) : unit =
    let target = NesMachine.frameCount m + 1UL

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

let private compare (loop: Loop) (loopOff: int) (render: bool) : unit =
    let bytes = rom loop loopOff render
    let slow = machine bytes

    let emu =
        match NesEmulator.LoadRomBytes bytes with
        | Ok e -> e
        | Error e -> failwith $"{e}"

    let fast = emu.Machine
    let name = $"{loop} ${0x8000 + loopOff:X4} render={render}"

    for frame in 1..90 do
        stepFrame slow
        (emu :> IEmulator).RunFrame()
        let a = line slow
        let b = line fast

        if a <> b then
            failwith $"{name}: {frame} フレーム目で食い違った。1 命令ずつ [{a}] / 早送り [{b}]"

        let _, sa = NesMachine.drainAudio slow
        let _, sb = NesMachine.drainAudio fast
        Assert.True((sa = sb), $"{name}: {frame} フレーム目の音が食い違った（{sa.Length} / {sb.Length} 個）")

        Assert.True(
            ((NesMachine.ppu slow).FrameBuffer = (NesMachine.ppu fast).FrameBuffer),
            $"{name}: {frame} フレーム目の画面が食い違った"
        )

    if loop <> JmpSelf then
        Assert.True(NesMachine.peek fast 0x12us >= 80uy, $"{name}: ループを抜けた回数が {NesMachine.peek fast 0x12us}")

[<Fact>]
let ``空回りのループを早送りしても、1 命令ずつ回したのとフレームごとに同じ`` () =
    for loop, off in cases do
        compare loop off false
        compare loop off true

let private countFrame (m: NesMachine) : int =
    let target = NesMachine.frameCount m + 1UL
    let mutable steps = 0

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> steps <- steps + 1

    steps

[<Fact>]
let ``IdleSkip を切ると 1 命令ずつと同じ数だけ走らせ、入れ直すと次のコマから早送りする`` () =
    for loop, off in cases do
        let bytes = rom loop off true
        let slow = machine bytes

        let emu =
            match NesEmulator.LoadRomBytes bytes with
            | Ok e -> e
            | Error e -> failwith $"{e}"

        Assert.True emu.IdleSkip

        for frame in 1..30 do
            let on = frame <= 10 || frame > 20
            emu.IdleSkip <- on
            let steps = countFrame slow
            (emu :> IEmulator).RunFrame()
            let name = $"{loop} ${0x8000 + off:X4}: {frame} フレーム目"
            Assert.True((line slow = line emu.Machine), $"{name} の状態が食い違った")

            if not on then
                Assert.True((emu.LastSteps = steps), $"{name}: なしで {emu.LastSteps} 命令、1 命令ずつで {steps} 命令")
            elif frame > 2 then
                Assert.True(emu.LastSteps < steps / 2, $"{name}: ありで {emu.LastSteps} 命令、1 命令ずつで {steps} 命令")

[<Fact>]
let ``空回りに入ったら、次の決まった確認を待たずに早送りする`` () =
    let seen =
        [ for loop, off in cases do
              let emu =
                  match NesEmulator.LoadRomBytes(rom loop off false) with
                  | Ok e -> e
                  | Error e -> failwith $"{e}"

              for frame in 1..30 do
                  (emu :> IEmulator).RunFrame()

                  if frame > 2 then
                      yield $"{loop} ${0x8000 + off:X4}", emu.LastSteps ]

    let name, steps = seen |> List.maxBy snd
    Assert.True(steps < 64, $"{name}: 1 コマに {steps} 命令")

[<Fact>]
let ``3 つの形の空回りで、早送りが実際に起きる`` () =
    for loop, off in cases do
        let m = machine (rom loop off false)
        stepFrame m
        stepFrame m
        let mutable skips = 0

        for _ in 1..20000 do
            match NesMachine.stepInPlace m with
            | ValueSome e -> failwith $"{e}"
            | ValueNone ->
                let before = (NesMachine.cpu m).Cycles
                NesMachine.skipIdleLoop m |> ignore

                if (NesMachine.cpu m).Cycles > before then
                    skips <- skips + 1

        Assert.True(skips > 0, $"{loop} ${0x8000 + off:X4}: 早送りが 1 回も起きなかった")

let private marking = new System.Threading.ThreadLocal<bool>()

let private withMarked (op: int) (body: unit -> unit) : unit =
    let original = OpcodeTable.entry op
    let entry = original.Value

    OpcodeTable.replace op
    <| Some
        { entry with
            Execute =
                fun ctx r ->
                    let res = entry.Execute ctx r

                    if marking.Value then
                        ctx.Bus.Ram.[0x13] <- ctx.Bus.Ram.[0x13] + 1uy

                    res }

    marking.Value <- true

    try
        body ()
    finally
        marking.Value <- false
        OpcodeTable.replace op original

[<Fact>]
let ``命令表を差し替えたら、早送りせずに差し替えた命令を毎回走らせる`` () =
    for loop, op in [ JmpSelf, 0x4C; LdaBeq, 0xA5; LdaBeq, 0xF0; LdaBne, 0xA5; LdaBne, 0xD0 ] do
        withMarked op (fun () ->
            compare loop 0x100 false
            let m = machine (rom loop 0x100 false)

            for _ in 1..3 do
                stepFrame m

            Assert.True(NesMachine.peek m 0x13us > 0uy, $"{loop} ${op:X2}: 差し替えた命令が走っていない"))

[<Fact>]
let ``命令の中で CPU を差し替えたら、次の歩みは差し替えた CPU で進む`` () =
    let original = OpcodeTable.entry 0x4C
    let entry = original.Value
    let swapped = new System.Threading.ThreadLocal<bool>()
    let calls = ref 0

    OpcodeTable.replace 0x4C
    <| Some
        { entry with
            Execute =
                fun ctx r ->
                    let res = entry.Execute ctx r

                    if swapped.Value then
                        calls.Value <- calls.Value + 1
                        ctx.Cpu <- { ctx.Cpu with Y = ctx.Cpu.Y + 1uy }

                    res }

    swapped.Value <- true

    try
        let m = machine (rom JmpSelf 0x100 false)

        let mutable steps = 0

        while calls.Value < 2 && steps < 1000 do
            NesMachine.stepInPlace m |> ignore
            steps <- steps + 1

        Assert.Equal(2, calls.Value)

        let y0 = (NesMachine.cpu m).Y

        for _ in 1..50 do
            NesMachine.stepInPlace m |> ignore

        Assert.Equal(calls.Value, 52)
        Assert.Equal(y0 + 50uy, (NesMachine.cpu m).Y)
    finally
        swapped.Value <- false
        OpcodeTable.replace 0x4C original

[<Fact>]
let ``RunFrame の途中で命令が失敗したら、1 命令ずつ回したのと同じ歩数と理由で止まる`` () =
    let original = OpcodeTable.entry 0x4C
    let entry = original.Value
    let failing = new System.Threading.ThreadLocal<bool>()

    OpcodeTable.replace 0x4C
    <| Some
        { entry with
            Execute =
                fun ctx r ->
                    if failing.Value then
                        ValueSome(InvalidOpcode 0x4Cuy)
                    else
                        entry.Execute ctx r }

    failing.Value <- true

    try
        let bytes = rom JmpSelf 0x100 false
        let slow = machine bytes
        let mutable steps = 0
        let mutable error = ValueNone

        while error.IsNone && steps < 1000 do
            error <- NesMachine.stepInPlace slow

            if error.IsNone then
                steps <- steps + 1

        Assert.InRange(steps, 2, 100)

        let emu =
            match NesEmulator.LoadRomBytes bytes with
            | Ok e -> e
            | Error e -> failwith $"{e}"

        let thrown = Assert.ThrowsAny<exn>(fun () -> (emu :> IEmulator).RunFrame())
        Assert.Equal(sprintf "NesEmulator.RunFrame: step error at step %d: %A" steps error.Value, thrown.Message)
        Assert.Equal(line slow, line emu.Machine)
    finally
        failing.Value <- false
        OpcodeTable.replace 0x4C original
