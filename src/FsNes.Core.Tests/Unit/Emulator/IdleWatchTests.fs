[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.IdleWatchTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

type private Loop =
    | Scheduler
    | Nested of byte
    | CountdownX
    | CountdownY
    | IncZp
    | ReadVram
    | CliSei
    | TapPoke
    | CmpBeq

let rec private body (loop: Loop) : byte[] =
    let exit =
        [| 0xA9uy; 0x00uy; 0x85uy; 0x11uy; 0xE6uy; 0x12uy; 0x4Cuy; 0x00uy; 0x81uy |]

    match loop with
    | Scheduler ->
        [| 0xA2uy
           0x00uy
           0x86uy
           0x90uy
           0xA0uy
           0x04uy
           0xB5uy
           0x80uy
           0xC9uy
           0x04uy
           0xB0uy
           0x0Auy
           0xE8uy
           0xE8uy
           0xE8uy
           0xE8uy
           0x88uy
           0xD0uy
           0xF3uy
           0x4Cuy
           0x00uy
           0x81uy
           0xA9uy
           0x00uy
           0x85uy
           0x80uy
           0xE6uy
           0x12uy
           0x4Cuy
           0x00uy
           0x81uy |]
    | Nested turns ->
        let bytes = body Scheduler
        bytes.[5] <- turns
        bytes
    | CountdownY -> Array.append [| 0xA0uy; 0xC8uy; 0x88uy; 0xD0uy; 0xFDuy; 0xA5uy; 0x11uy; 0xF0uy; 0xF7uy |] exit
    | CountdownX -> Array.append [| 0xA2uy; 0xC8uy; 0xCAuy; 0xD0uy; 0xFDuy; 0xA5uy; 0x11uy; 0xF0uy; 0xF7uy |] exit
    | IncZp -> Array.append [| 0xE6uy; 0x14uy; 0xA5uy; 0x11uy; 0xF0uy; 0xFAuy |] exit
    | ReadVram -> Array.append [| 0xADuy; 0x07uy; 0x20uy; 0xA5uy; 0x11uy; 0xF0uy; 0xF9uy |] exit
    | CliSei -> Array.append [| 0x58uy; 0x78uy; 0xA5uy; 0x11uy; 0xF0uy; 0xFAuy |] exit
    | CmpBeq -> [| 0xA9uy; 0x00uy; 0xC5uy; 0x17uy; 0xF0uy; 0xFCuy |]
    | TapPoke ->
        [| 0xA5uy
           0x16uy
           0xD0uy
           0x03uy
           0x4Cuy
           0x00uy
           0x81uy
           0xE6uy
           0x12uy
           0x4Cuy
           0x09uy
           0x81uy |]

let private rom (loop: Loop) (frameIrq: bool) : byte[] =
    let setup =
        Array.concat
            [ [| 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy |]
              [| 0xA9uy; 0x00uy; 0x85uy; 0x11uy; 0x85uy; 0x80uy; 0x85uy; 0x90uy |]
              [| 0xA9uy
                 0x20uy
                 0x8Duy
                 0x06uy
                 0x20uy
                 0xA9uy
                 0x00uy
                 0x8Duy
                 0x06uy
                 0x20uy |]
              [| 0xA2uy; 0x00uy; 0x8Euy; 0x07uy; 0x20uy; 0xE8uy; 0xD0uy; 0xFAuy |]
              (if frameIrq then
                   [| 0xA9uy; 0x00uy; 0x8Duy; 0x17uy; 0x40uy; 0x58uy |]
               else
                   [| 0xA9uy; 0x40uy; 0x8Duy; 0x17uy; 0x40uy |])
              [| 0xA9uy; 0x80uy; 0x8Duy; 0x00uy; 0x20uy; 0x4Cuy; 0x00uy; 0x81uy |] ]

    let nmi =
        [| 0x48uy
           0xE6uy
           0x10uy
           0xADuy
           0x07uy
           0x20uy
           0x85uy
           0x15uy
           0xA9uy
           0x01uy
           0x85uy
           0x11uy
           0xA9uy
           0x05uy
           0x85uy
           0x80uy
           0x68uy
           0x40uy |]

    let irq = [| 0x48uy; 0xADuy; 0x15uy; 0x40uy; 0xE6uy; 0x13uy; 0x68uy; 0x40uy |]

    let prg = Array.zeroCreate<byte> 16384
    Array.blit setup 0 prg 0 setup.Length
    let b = body loop
    Array.blit b 0 prg 0x100 b.Length
    Array.blit nmi 0 prg 0x1000 nmi.Length
    Array.blit irq 0 prg 0x1100 irq.Length
    Array.blit [| 0x00uy; 0x90uy; 0x00uy; 0x80uy; 0x00uy; 0x91uy |] 0 prg 0x3FFA 6
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
    Array.concat [ header; Array.zeroCreate 10; prg; Array.zeroCreate 8192 ]

let private machine (bytes: byte[]) : NesMachine =
    match NesMachine.loadRomBytes bytes with
    | Ok m -> m
    | Error e -> failwith $"{e}"

let private line (m: NesMachine) : string =
    let c = NesMachine.cpu m

    let ram =
        [ 0x10us; 0x11us; 0x12us; 0x13us; 0x14us; 0x15us; 0x80us; 0x90us ]
        |> List.map (fun a -> $"{NesMachine.peek m a:X2}")
        |> String.concat " "

    $"PC={c.PC:X4} A={c.A:X2} X={c.X:X2} Y={c.Y:X2} P={c.P:X2} SP={c.SP:X2} cyc={c.Cycles} ram={ram} v={(NesMachine.ppu m).V:X4}"

let private stepFrame (m: NesMachine) : unit =
    let target = NesMachine.frameCount m + 1UL

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

let private compare (loop: Loop) (frameIrq: bool) : unit =
    let bytes = rom loop frameIrq
    let slow = machine bytes

    let emu =
        match NesEmulator.LoadRomBytes bytes with
        | Ok e -> e
        | Error e -> failwith $"{e}"

    let fast = emu.Machine
    let name = $"{loop} frameIrq={frameIrq}"

    for frame in 1..60 do
        stepFrame slow
        (emu :> IEmulator).RunFrame()
        let a = line slow
        let b = line fast

        if a <> b then
            failwith $"{name}: {frame} フレーム目で食い違った。1 命令ずつ [{a}] / 早送り [{b}]"

        let _, sa = NesMachine.drainAudio slow
        let _, sb = NesMachine.drainAudio fast
        Assert.True((sa = sb), $"{name}: {frame} フレーム目の音が食い違った（{sa.Length} / {sb.Length} 個）")

    Assert.True(NesMachine.peek fast 0x12us >= 50uy, $"{name}: ループを抜けた回数が {NesMachine.peek fast 0x12us}")

    if frameIrq then
        Assert.True(NesMachine.peek fast 0x13us > 0uy, $"{name}: IRQ が 1 回も入っていない")

let private skips (loop: Loop) (frameIrq: bool) : int =
    let m = machine (rom loop frameIrq)
    stepFrame m
    stepFrame m
    let watch = IdleWatch()

    for _ in 1..20000 do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> NesMachine.watchIdle m watch |> ignore

    watch.Skips

[<Fact>]
let ``RAM と PRG だけを読んで同じ状態に戻るループを早送りしても、1 命令ずつ回したのとフレームごとに同じ`` () =
    compare Scheduler false
    compare Scheduler true

[<Fact>]
let ``同じ値を書き直すだけのループは早送りする`` () =
    Assert.True(skips Scheduler false > 0)
    Assert.True(skips Scheduler true > 0)

[<Fact>]
let ``毎周 RAM の値が変わるループ、I/O を読むループ、割り込みの許可を変えるループは早送りしない`` () =
    for loop, frameIrq in [ IncZp, false; ReadVram, false; CliSei, true ] do
        Assert.Equal($"{loop} 0", $"{loop} {skips loop frameIrq}")
        compare loop frameIrq

let private tapExit (setAt: uint16) : string =
    let m = machine (rom TapPoke false)
    stepFrame m
    stepFrame m
    let watch = IdleWatch()
    let tap = NesMachine.busTap m
    let marks = Array.zeroCreate<byte> 65536
    marks.[0x8105] <- 1uy
    let mutable setCycles = -1.0
    let mutable skipsAtSet = 0
    let mutable result = ""
    let mutable n = 0

    while result = "" && n < 200000 do
        n <- n + 1

        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> NesMachine.watchIdle m watch |> ignore

        let cpu = NesMachine.cpu m

        if setCycles < 0.0 && watch.Pc = 0x8100 && cpu.PC = setAt then
            setCycles <- cpu.Cycles
            skipsAtSet <- watch.Skips

            tap.Set(
                marks,
                fun _ _ _ _ ->
                    NesMachine.poke m 0x16us 1uy |> ignore
                    tap.Clear()
            )
        elif setCycles >= 0.0 && cpu.PC = 0x8107us then
            result <- $"{cpu.Cycles - setCycles <= 30.0} {watch.Skips - skipsAtSet}"

    result

[<Fact>]
let ``Tap のコールバックが RAM を書き換えて自分を外したループは早送りしない`` () =
    Assert.Equal("$8100 True 0", $"$8100 {tapExit 0x8100us}")
    Assert.Equal("$8104 True 0", $"$8104 {tapExit 0x8104us}")

let private stepWatching (m: NesMachine) (watch: IdleWatch) : unit =
    let target = NesMachine.frameCount m + 1UL
    NesMachine.resetWatch m watch

    while NesMachine.frameCount m < target do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> NesMachine.watchIdle m watch |> ignore

[<Fact>]
let ``前のフレームのセーブステートに戻しても、次のフレームから早送りする`` () =
    let m = machine (rom Scheduler false)
    let watch = IdleWatch()
    stepFrame m
    stepFrame m
    let saved = SaveState.toDto m

    for _ in 1..12 do
        stepWatching m watch

    let ahead = line m

    match SaveState.applyDto m saved with
    | Ok _ -> ()
    | Error e -> failwith e

    let before = watch.Skips

    for _ in 1..12 do
        stepWatching m watch

    Assert.Equal(ahead, line m)
    Assert.True(watch.Skips - before >= 12, $"巻き戻したあとの 12 フレームで早送りが {watch.Skips - before} 回")

[<Fact>]
let ``前からある 3 引数の idleCheck は、見張りなしで既知の 2 つの形だけを見る`` () =
    let m = machine (rom Scheduler false)
    stepFrame m
    stepFrame m
    let mutable ones = 0

    for _ in 1..20000 do
        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone ->
            if NesMachine.idleCheck m System.UInt64.MaxValue 0 = 1 then
                ones <- ones + 1

    Assert.Equal(0, ones)
    Assert.True(NesMachine.idleCheck m (NesMachine.frameCount m) 0 > 1)

let private executedCycles (m: NesMachine) (watch: IdleWatch) : float =
    let target = NesMachine.frameCount m + 1UL
    NesMachine.resetWatch m watch
    let mutable steps = 0
    let mutable nextCheck = 0
    let mutable executed = 0.0

    while NesMachine.frameCount m < target do
        let before = (NesMachine.cpu m).Cycles

        match NesMachine.stepInPlace m with
        | ValueSome e -> failwith $"{e}"
        | ValueNone -> ()

        executed <- executed + ((NesMachine.cpu m).Cycles - before)
        steps <- steps + 1

        if steps >= nextCheck then
            nextCheck <- NesMachine.idleCheckWatching m watch target steps

    executed

[<Fact>]
let ``CMP で待つ 2 命令のループに入ったら、次の決まった確認を待たずに早送りする`` () =
    let emu =
        match NesEmulator.LoadRomBytes(rom CmpBeq false) with
        | Ok e -> e
        | Error e -> failwith $"{e}"

    let steps =
        [ for _ in 1..30 do
              (emu :> IEmulator).RunFrame()
              emu.LastSteps ]
        |> List.skip 3
        |> List.max

    Assert.True(steps < 100, $"1 コマに {steps} 命令")

[<Fact>]
let ``2 命令の待ちループは、確かめる歩みがどちらの命令に当たるフレームでも早送りする`` () =
    let m = machine (rom CmpBeq false)
    let watch = IdleWatch()
    stepFrame m
    stepFrame m

    let slow =
        [ for frame in 1..60 do
              let executed = executedCycles m watch

              if executed > 10000.0 then
                  $"{frame}:{executed}" ]

    Assert.Equal("", String.concat " " slow)

[<Fact>]
let ``内側に数え下ろしのある待ちループも、64 命令で 1 周するなら早送りする`` () =
    for turns in [ 2uy; 4uy; 5uy; 6uy ] do
        let m = machine (rom (Nested turns) false)
        let watch = IdleWatch()
        stepFrame m
        stepFrame m

        let executed =
            [ for _ in 1..30 -> executedCycles m watch ] |> List.skip 5 |> List.average

        Assert.True(executed < 10000.0, $"内側 {turns} 周: 1 コマに {executed} サイクル")
        compare (Nested turns) false

[<Fact>]
let ``64 命令で終わらない数え下ろしは、1 周見たところで見張りをやめる`` () =
    for loop in [ CountdownX; CountdownY ] do
        let m = machine (rom loop false)
        let watch = IdleWatch()
        stepFrame m
        stepFrame m
        let mutable started = 0
        let mutable late = 0

        for _ in 1..200000 do
            match NesMachine.stepInPlace m with
            | ValueSome e -> failwith $"{e}"
            | ValueNone -> NesMachine.watchIdle m watch |> ignore

            if watch.Pc = 0x8102 && max watch.X watch.Y > 64uy then
                if watch.Steps = 0 then
                    started <- started + 1
                elif watch.Steps >= 2 then
                    late <- late + 1

        Assert.True(started > 0, $"{loop}: 長い数え下ろしの途中から見張り始めた回が無い")
        Assert.Equal($"{loop} 0", $"{loop} {late}")
        compare loop false

[<Fact>]
let ``64 命令で外側まで 1 周するなら、内側の数え下ろしの途中では見張りをやめない`` () =
    for turns in [ 2uy; 4uy; 5uy; 6uy ] do
        let m = machine (rom (Nested turns) false)
        let watch = IdleWatch()
        stepFrame m
        stepFrame m
        let mutable started = 0
        let mutable dropped = 0

        for _ in 1..200000 do
            let from = (NesMachine.cpu m).PC

            match NesMachine.stepInPlace m with
            | ValueSome e -> failwith $"{e}"
            | ValueNone -> ()

            let watching = watch.Pc = 0x8106
            NesMachine.watchIdle m watch |> ignore
            let cpu = NesMachine.cpu m

            if watch.Pc = 0x8106 && watch.Steps = 0 then
                started <- started + 1
            elif
                watching
                && watch.Pc < 0
                && from = 0x8111us
                && cpu.PC = 0x8106us
                && not cpu.NmiPending
                && cpu.IrqDelay = 0
            then
                dropped <- dropped + 1

        Assert.True(started > 0, $"内側 {turns} 周: 内側の頭から見張り始めた回が無い")
        Assert.Equal($"{turns} 0", $"{turns} {dropped}")
