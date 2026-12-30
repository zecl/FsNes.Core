[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.WaitLoopSkipTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

// 番地は $11 が NMI の書き換える旗、$14 が 5 のまま、$0314 が 7 のまま、$15 と $16 が輪の中で動く数
type private Loop =
    { Name: string
      Body: byte list
      Close: byte
      A: byte
      Waiting: byte
      Woken: byte }

let private wait name body close waiting woken =
    { Name = name
      Body = body
      Close = close
      A = 1uy
      Waiting = waiting
      Woken = woken }

let private forever name body = wait name body 0x4Cuy 0uy 0uy

let private waits =
    [ wait "lda bpl" [ 0xA5uy; 0x11uy ] 0x10uy 0x00uy 0x80uy
      wait "lda bmi" [ 0xA5uy; 0x11uy ] 0x30uy 0x80uy 0x00uy
      wait "lda abs beq" [ 0xADuy; 0x11uy; 0x08uy ] 0xF0uy 0uy 1uy
      wait "bit bpl" [ 0x24uy; 0x11uy ] 0x10uy 0x00uy 0x80uy
      wait "bit bmi" [ 0x24uy; 0x11uy ] 0x30uy 0x80uy 0x00uy
      wait "bit bvc" [ 0x24uy; 0x11uy ] 0x50uy 0x80uy 0x40uy
      wait "bit bvs" [ 0x24uy; 0x11uy ] 0x70uy 0x40uy 0x80uy
      wait "bit beq" [ 0x24uy; 0x11uy ] 0xF0uy 0xFEuy 0x01uy
      wait "bit abs bne" [ 0x2Cuy; 0x11uy; 0x00uy ] 0xD0uy 0x01uy 0xFEuy
      wait "lda cmp beq" [ 0xA5uy; 0x14uy; 0xC5uy; 0x11uy ] 0xF0uy 5uy 6uy
      wait "lda cmp bne" [ 0xA5uy; 0x14uy; 0xC5uy; 0x11uy ] 0xD0uy 6uy 5uy
      wait "lda cmp bcc" [ 0xA5uy; 0x14uy; 0xC5uy; 0x11uy ] 0x90uy 6uy 5uy
      wait "lda cmp bcs" [ 0xA5uy; 0x14uy; 0xC5uy; 0x11uy ] 0xB0uy 5uy 6uy
      wait "lda cmp bmi" [ 0xA5uy; 0x14uy; 0xC5uy; 0x11uy ] 0x30uy 6uy 5uy
      { wait "cmp abs beq" [ 0xCDuy; 0x11uy; 0x00uy ] 0xF0uy 5uy 6uy with
          A = 5uy }
      { wait "cmp bne" [ 0xC5uy; 0x11uy ] 0xD0uy 5uy 9uy with
          A = 9uy }
      wait "lda の写し cmp beq" [ 0xADuy; 0x14uy; 0x0Buy; 0xC5uy; 0x11uy ] 0xF0uy 7uy 6uy
      wait "lda and beq" [ 0xA5uy; 0x11uy; 0x29uy; 0x10uy ] 0xF0uy 0x2Fuy 0x10uy
      wait "lda and bpl" [ 0xA5uy; 0x11uy; 0x29uy; 0xF0uy ] 0x10uy 0x2Fuy 0x80uy
      wait "lda cmp # bne" [ 0xA5uy; 0x11uy; 0xC9uy; 0x05uy ] 0xD0uy 0uy 5uy
      wait "sec lda bcs" [ 0xA5uy; 0x11uy; 0xC9uy; 0x05uy; 0x38uy; 0xA5uy; 0x11uy ] 0xF0uy 0uy 1uy
      wait "inc lda beq" [ 0xE6uy; 0x15uy; 0xA5uy; 0x11uy ] 0xF0uy 0uy 1uy ]

let private countings =
    [ forever "inc" [ 0xE6uy; 0x15uy ]
      forever "inc inc" [ 0xE6uy; 0x15uy; 0xE6uy; 0x15uy ]
      forever "inc clc lda adc sta" [ 0xE6uy; 0x15uy; 0x18uy; 0xA5uy; 0x15uy; 0x65uy; 0x14uy; 0x85uy; 0x15uy ]
      forever "sec lda adc # sta" [ 0x38uy; 0xA5uy; 0x15uy; 0x69uy; 0x43uy; 0x85uy; 0x15uy ]
      forever "clc lda k adc sta" [ 0x18uy; 0xA5uy; 0x14uy; 0x65uy; 0x15uy; 0x85uy; 0x15uy ]
      forever "clc lda sta lda" [ 0x18uy; 0xA5uy; 0x15uy; 0x69uy; 0x07uy; 0x85uy; 0x15uy; 0xA5uy; 0x14uy ] ]

let private notSkipped =
    [ forever
          "3 倍足す 1"
          [ 0x38uy
            0xA5uy
            0x15uy
            0x65uy
            0x15uy
            0x18uy
            0x65uy
            0x15uy
            0x85uy
            0x15uy ]
      forever "2 つ数える" [ 0xE6uy; 0x15uy; 0xE6uy; 0x16uy ]
      forever "写すだけ" [ 0xE6uy; 0x15uy; 0xA5uy; 0x14uy; 0x85uy; 0x15uy ]
      forever "くり上がりが残る" [ 0xA5uy; 0x15uy; 0x65uy; 0x14uy; 0x85uy; 0x15uy ]
      forever "A を足していく" [ 0x18uy; 0x69uy; 0x01uy; 0x85uy; 0x15uy ]
      forever "数えた値を AND" [ 0xE6uy; 0x15uy; 0xA5uy; 0x15uy; 0x29uy; 0x3Fuy; 0x85uy; 0x15uy ]
      wait "数えた値で抜ける" [ 0xE6uy; 0x15uy; 0xA5uy; 0x15uy ] 0xD0uy 0uy 0uy
      wait "数えて抜ける" [ 0xE6uy; 0x15uy ] 0xD0uy 0uy 0uy
      wait "読んでから数えて抜ける" [ 0xA5uy; 0x14uy; 0xE6uy; 0x15uy ] 0xD0uy 0uy 0uy
      { wait "入ったときの A を比べてから書き換える" [ 0xC9uy; 0x09uy; 0xA5uy; 0x14uy ] 0xB0uy 0uy 0uy with
          A = 9uy }
      forever "$A120 を回ってくる" [ 0xE6uy; 0x15uy; 0x4Cuy; 0x20uy; 0xA1uy ] ]

type private Sound =
    | Quiet
    | FrameIrq
    | Dmc

let private size (loop: Loop) =
    loop.Body.Length + (if loop.Close = 0x4Cuy then 3 else 2)

let private rom (loop: Loop) (loopAt: int) (sound: Sound) (busy: byte) : byte[] =
    let store (v: byte) (addr: int) =
        [| 0xA9uy; v; 0x8Duy; byte addr; byte (addr >>> 8) |]

    let entry =
        Array.concat
            [ store loop.Waiting 0x11
              [| 0xA2uy; busy; 0xE6uy; 0x16uy; 0xCAuy; 0xD0uy; 0xFBuy |]
              [| 0xA9uy; loop.A |] ]

    let entryAt = loopAt - entry.Length

    let setup =
        Array.concat
            [ [| 0x78uy; 0xD8uy; 0xA2uy; 0xFFuy; 0x9Auy |]
              store 5uy 0x14
              store 7uy 0x0314
              store (if sound = FrameIrq then 0x00uy else 0x40uy) 0x4017
              (if sound = Dmc then
                   Array.concat [ store 0x4Fuy 0x4010; store 0x04uy 0x4013; store 0x10uy 0x4015 ]
               else
                   [||])
              store 0x1Euy 0x2001
              store 0x80uy 0x2000
              [| 0x58uy; 0x4Cuy; byte entryAt; byte (entryAt >>> 8) |] ]

    let close =
        if loop.Close = 0x4Cuy then
            [| 0x4Cuy; byte loopAt; byte (loopAt >>> 8) |]
        else
            [| loop.Close; byte -(size loop) |]

    let after = [| 0xE6uy; 0x12uy; 0x4Cuy; byte entryAt; byte (entryAt >>> 8) |]

    let nmi =
        [| 0x48uy
           0xE6uy
           0x10uy
           0xA9uy
           loop.Woken
           0x85uy
           0x11uy
           0xA5uy
           0x15uy
           0x8Duy
           0x02uy
           0x40uy
           0x68uy
           0x40uy |]

    let irq =
        [| 0x48uy
           0xE6uy
           0x13uy
           0xA5uy
           0x15uy
           0x8Duy
           0x11uy
           0x40uy
           0xADuy
           0x15uy
           0x40uy
           0x68uy
           0x40uy |]

    let prg = Array.create 16384 0xEAuy
    Array.blit setup 0 prg 0 setup.Length
    Array.blit entry 0 prg (entryAt - 0x8000) entry.Length

    Array.blit
        (Array.concat [ Array.ofList loop.Body; close; after ])
        0
        prg
        (loopAt - 0x8000)
        (size loop + after.Length)

    Array.blit [| 0x4Cuy; byte loopAt; byte (loopAt >>> 8) |] 0 prg 0x2120 3
    Array.blit nmi 0 prg 0x1000 nmi.Length
    Array.blit irq 0 prg 0x1100 irq.Length
    Array.blit [| 0x00uy; 0x90uy; 0x00uy; 0x80uy; 0x00uy; 0x91uy |] 0 prg 0x3FFA 6
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
    Array.concat [ header; Array.zeroCreate 10; prg; Array.zeroCreate 8192 ]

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

    for frame in 1..30 do
        stepFrame slow
        (fast :> IEmulator).RunFrame()
        let _, a = NesMachine.drainAudio slow
        let _, b = NesMachine.drainAudio fast.Machine
        Assert.True((a = b), $"{name}: {frame} フレーム目の音が食い違った")
        Assert.True((state slow = state fast.Machine), $"{name}: {frame} フレーム目の状態が食い違った")

    let nmis = NesMachine.peek fast.Machine 0x10us
    Assert.True(nmis >= 25uy, $"{name}: NMI が {nmis} 回")

let private steps (bytes: byte[]) : float =
    let emu = load bytes

    [ for frame in 1..40 do
          (emu :> IEmulator).RunFrame()

          if frame > 10 then
              yield emu.LastSteps ]
    |> List.averageBy float

[<Fact>]
let ``待つ輪と数える輪を早送りしても、1 命令ずつ回したときとセーブの中身も音も同じ`` () =
    for loop in waits @ countings @ notSkipped do
        for loopAt in [ 0x8120; 0x8200 - size loop; 0x8200 - size loop + 1; 0x81FF ] do
            for sound in [ Quiet; FrameIrq; Dmc ] do
                sameAsStepping $"{loop.Name} ${loopAt:X4} {sound}" (rom loop loopAt sound 3uy)

[<Fact>]
let ``待つ輪からは、NMI が旗を変えたら毎フレーム抜ける`` () =
    for loop in waits do
        let emu = load (rom loop 0x8120 Quiet 3uy)

        for _ in 1..40 do
            (emu :> IEmulator).RunFrame()

        let laps = NesMachine.peek emu.Machine 0x12us
        Assert.True(laps >= 35uy && laps <= 41uy, $"{loop.Name}: 抜けた回数が {laps}")

// 前の見張りは、忙しいループのあとに間隔を最大 4096 サイクルまで広げる
[<Fact>]
let ``忙しいループのあとでも、待つ輪と数える輪にはすぐ気づく`` () =
    for loop in waits @ countings do
        let busy = steps (rom loop 0x8120 Quiet 200uy)
        Assert.True(busy < 1100.0, $"{loop.Name}: 1 フレームに {busy} 命令")

[<Fact>]
let ``1 つの足し算で表せない輪は、早送りしない`` () =
    for loop in notSkipped do
        let ran = steps (rom loop 0x8120 Quiet 3uy)
        Assert.True(ran > 5000.0, $"{loop.Name}: 1 フレームに {ran} 命令")

// 前の周の A に足していく輪は、数が 8 周で落ち着くので、命令の数では見分けられない
[<Fact>]
let ``輪の頭に来たらその場で飛ばし、前の周の A が残る輪は飛ばさない`` () =
    let skipped (loop: Loop) : float =
        let m = (load (rom loop 0x8120 Quiet 3uy)).Machine

        for _ in 1..10 do
            stepFrame m

        let toHead () =
            NesMachine.stepInPlace m |> ignore

            while (NesMachine.cpu m).PC <> 0x8120us do
                NesMachine.stepInPlace m |> ignore

        while (NesMachine.ppu m).Scanline <> 20 do
            NesMachine.stepInPlace m |> ignore

        for _ in 1..3 do
            toHead ()

        Assert.True(NesMachine.poke m 0x15us 1uy)
        let before = (NesMachine.cpu m).Cycles
        NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 |> ignore
        (NesMachine.cpu m).Cycles - before

    Assert.True(skipped (forever "" [ 0x18uy; 0xA5uy; 0x14uy; 0x65uy; 0x15uy; 0x85uy; 0x15uy ]) > 1000.0)
    Assert.True(skipped (wait "" [ 0xADuy; 0x14uy; 0x0Buy; 0xC5uy; 0x11uy ] 0xF0uy 7uy 6uy) > 1000.0)
    Assert.Equal(0.0, skipped (forever "" [ 0x18uy; 0x65uy; 0x15uy; 0x85uy; 0x15uy ]))

// 控えを読み違えても結果は同じで、遅くなるだけなので、ほかの試験では気づけない
[<Fact>]
let ``輪の控えに別の番地や、抜ける番だった周が残っていても、待つ輪は飛ばす`` () =
    let loop = wait "" [ 0xADuy; 0x14uy; 0x0Buy; 0xC5uy; 0x11uy ] 0xF0uy 7uy 6uy
    let m = (load (rom loop 0x8120 Quiet 3uy)).Machine

    for _ in 1..10 do
        stepFrame m

    let toHead () =
        NesMachine.stepInPlace m |> ignore

        while (NesMachine.cpu m).PC <> 0x8120us do
            NesMachine.stepInPlace m |> ignore

    while (NesMachine.ppu m).Scanline <> 20 do
        NesMachine.stepInPlace m |> ignore

    toHead ()
    let ofOthers = Array.create (IdleWatch()).LoopNotes.Length (0x12345 <<< 6)

    let skipped (notes: int[]) : float * int[] =
        let watch = IdleWatch()
        Array.blit notes 0 watch.LoopNotes 0 notes.Length
        let before = (NesMachine.cpu m).Cycles
        NesMachine.idleCheckWatching m watch System.UInt64.MaxValue 0 |> ignore
        (NesMachine.cpu m).Cycles - before, watch.LoopNotes

    Assert.True(NesMachine.poke m 0x11us 6uy)
    let cycles, notes = skipped ofOthers
    Assert.Equal(0.0, cycles)
    Assert.NotEqual<int[]>(ofOthers, notes)
    Assert.True(NesMachine.poke m 0x11us 7uy)
    Assert.True(fst (skipped notes) > 1000.0)

// $A519 から読むと jmp $A518、$A518 から読むと lda $4C のあとに clc が PRG の終わりまで続く
[<Fact>]
let ``輪の頭から読むと命令の切れ目がずれて、閉じる所が見つからない並びでも落ちない`` () =
    let prg = Array.create 16384 0x18uy
    Array.blit [| 0xA5uy; 0x4Cuy; 0x18uy; 0xA5uy |] 0 prg 0x2518 4
    Array.blit [| 0x18uy; 0xA5uy |] 0 prg 0x3FFC 2
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]

    let m =
        (load (Array.concat [ header; Array.zeroCreate 10; prg; Array.zeroCreate 8192 ])).Machine

    Assert.Equal(0xA518us, (NesMachine.cpu m).PC)
    (NesMachine.cpu m).PC <- 0xA519us
    Assert.True(NesMachine.idleCheckWatching m (IdleWatch()) System.UInt64.MaxValue 0 > 16)
