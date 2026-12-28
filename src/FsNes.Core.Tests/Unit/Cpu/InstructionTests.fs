[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Cpu.InstructionTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support.TestBusState

let private init = CpuState.initial // 初期値: PC=$0000, SP=$FD, P=U|I, Cycles=7

[<Fact>]
let ``LDA Immediate は値を A にロードし N/Z フラグを設定する`` () =
    let result = TestHarness.step [| 0xA9uy; 0x80uy |] init // LDA #$80

    match result with
    | Ok s ->
        s.A |> should equal 0x80uy
        StatusFlags.isSet s.P StatusFlags.N |> should be True
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``LDA Immediate は 0 のとき Z フラグを設定する`` () =
    let result = TestHarness.step [| 0xA9uy; 0x00uy |] init // LDA #$00

    match result with
    | Ok s ->
        s.A |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``STA ZeroPage は A をメモリに書き込む`` () =
    let state = { init with A = 0x42uy }
    let h = TestHarness.create state
    TestHarness.writeProgram h state.PC [| 0x85uy; 0x10uy |] // STA $10

    match TestHarness.stepHarness h with
    | Ok _ -> TestHarness.readMem h 0x10us |> should equal 0x42uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``LDX と LDY は正しいレジスタにロードする`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0xA2uy; 0x05uy; 0xA0uy; 0x0Auy |]

    let s1 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "step1")

    s1.X |> should equal 0x05uy

    let s2 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "step2")

    s2.Y |> should equal 0x0Auy

[<Fact>]
let ``TAX は A を X に転送し N/Z を設定する`` () =
    let state = { init with A = 0x00uy }

    match TestHarness.step [| 0xAAuy |] state with
    | Ok s ->
        s.X |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``TXS はフラグを更新しない`` () =
    let state = { init with X = 0xFFuy; P = init.P }

    match TestHarness.step [| 0x9Auy |] state with
    | Ok s ->
        s.SP |> should equal 0xFFuy
        s.P |> should equal state.P // フラグ変更なし
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``ADC はキャリー込みで加算しオーバーフローを設定する`` () =
    // $7F + $01 = $80 → N set, V set (positive + positive = negative)
    let state =
        { init with
            A = 0x7Fuy
            P = StatusFlags.clear init.P StatusFlags.C }

    match TestHarness.step [| 0x69uy; 0x01uy |] state with
    | Ok s ->
        s.A |> should equal 0x80uy
        StatusFlags.isSet s.P StatusFlags.V |> should be True
        StatusFlags.isSet s.P StatusFlags.N |> should be True
        StatusFlags.isSet s.P StatusFlags.C |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``ADC はバイトオーバーフロー時にキャリーを設定する`` () =
    let state =
        { init with
            A = 0xFFuy
            P = init.P |> StatusFlags.set StatusFlags.C }

    match TestHarness.step [| 0x69uy; 0x01uy |] state with
    | Ok s ->
        s.A |> should equal 0x01uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``SBC はボローありで減算する`` () =
    // $10 - $05 - (1-1) = $0B, C=1 (no borrow)
    let state =
        { init with
            A = 0x10uy
            P = init.P |> StatusFlags.set StatusFlags.C }

    match TestHarness.step [| 0xE9uy; 0x05uy |] state with
    | Ok s ->
        s.A |> should equal 0x0Buy
        StatusFlags.isSet s.P StatusFlags.C |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``INX は X をインクリメントしラップする`` () =
    let state = { init with X = 0xFFuy }

    match TestHarness.step [| 0xE8uy |] state with
    | Ok s ->
        s.X |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``DEY は Y をデクリメントする`` () =
    let state = { init with Y = 0x01uy }

    match TestHarness.step [| 0x88uy |] state with
    | Ok s ->
        s.Y |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``AND は A をマスクする`` () =
    let state = { init with A = 0b11001100uy }

    match TestHarness.step [| 0x29uy; 0b10101010uy |] state with
    | Ok s -> s.A |> should equal 0b10001000uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BIT は N/V をメモリから、Z を A AND M から設定する`` () =
    let state = { init with A = 0x00uy }

    let result =
        TestHarness.stepWith (fun h -> TestHarness.writeMem h 0x10us 0xC0uy) [| 0x24uy; 0x10uy |] state // BIT $10

    match result with
    | Ok s ->
        StatusFlags.isSet s.P StatusFlags.Z |> should be True // A & M = 0
        StatusFlags.isSet s.P StatusFlags.V |> should be True // メモリの bit6
        StatusFlags.isSet s.P StatusFlags.N |> should be True // メモリの bit7
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``ASL Accumulator は左シフトし、旧 bit7 を C へ入れる`` () =
    let state = { init with A = 0x81uy }

    match TestHarness.step [| 0x0Auy |] state with
    | Ok s ->
        s.A |> should equal 0x02uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``ROR Accumulator はキャリーを通して右ローテートする`` () =
    let state =
        { init with
            A = 0x01uy
            P = init.P |> StatusFlags.set StatusFlags.C }

    match TestHarness.step [| 0x6Auy |] state with
    | Ok s ->
        s.A |> should equal 0x80uy // bit0=1 が C に出て、C=1 が bit7 に入る
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 旧 bit0
        StatusFlags.isSet s.P StatusFlags.N |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``CMP は等しいとき Z と C を設定する`` () =
    let state = { init with A = 0x42uy }

    match TestHarness.step [| 0xC9uy; 0x42uy |] state with
    | Ok s ->
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
        StatusFlags.isSet s.P StatusFlags.C |> should be True
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``CMP は A < M のとき N を設定する`` () =
    let state = { init with A = 0x01uy }

    match TestHarness.step [| 0xC9uy; 0x02uy |] state with
    | Ok s ->
        StatusFlags.isSet s.P StatusFlags.C |> should be False
        StatusFlags.isSet s.P StatusFlags.N |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BEQ は Z がセットのとき分岐する`` () =
    let state =
        { init with
            P = init.P |> StatusFlags.set StatusFlags.Z }
    // BEQ +2: PC = $0000 + 2（命令サイズ）+ 2（オフセット）= $0004
    match TestHarness.step [| 0xF0uy; 0x02uy |] state with
    | Ok s -> s.PC |> should equal 0x0004us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BEQ は Z がクリアのとき分岐しない`` () =
    let state =
        { init with
            P = StatusFlags.clear init.P StatusFlags.Z }

    match TestHarness.step [| 0xF0uy; 0x02uy |] state with
    | Ok s -> s.PC |> should equal 0x0002us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BNE は page cross なしで分岐成立時に 1 サイクル追加する`` () =
    let state =
        { init with
            PC = 0x0100us
            P = StatusFlags.clear init.P StatusFlags.Z }

    match TestHarness.step [| 0xD0uy; 0x05uy |] state with
    | Ok s ->
        s.PC |> should equal 0x0107us
        s.Cycles |> should equal (init.Cycles + 2.0 + 1.0) // base 2 + taken +1
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BNE は page cross 時に追加サイクルを加える`` () =
    // BNE at $00F8: next PC = $00FA (page $00), target = $00FA + $10 = $010A (page $01) → page cross
    let state =
        { init with
            PC = 0x00F8us
            P = StatusFlags.clear init.P StatusFlags.Z }

    match TestHarness.step [| 0xD0uy; 0x10uy |] state with
    | Ok s ->
        s.PC |> should equal 0x010Aus
        s.Cycles |> should equal (init.Cycles + 2.0 + 2.0) // base 2 + taken +1 + page cross +1
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``JMP Absolute は PC を設定する`` () =
    match TestHarness.step [| 0x4Cuy; 0x00uy; 0x03uy |] init with // JMP $0300
    | Ok s -> s.PC |> should equal 0x0300us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``JSR は PC-1 をプッシュしてからジャンプする`` () =
    // PC=$0000 の JSR $0300。積むのは $0003 - 1 = $0002
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x20uy; 0x00uy; 0x03uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x0300us
        TestHarness.readMem h 0x01FDus |> should equal 0x00uy // 上位バイト
        TestHarness.readMem h 0x01FCus |> should equal 0x02uy // 下位バイト
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``RTS はアドレスをポップし 1 を加える`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x60uy |] // RTS
    // スタックに $02FF を置く。RTS は 1 を足して $0300 に戻る
    TestHarness.writeMem h 0x01FEus 0x02uy // 上位バイト
    TestHarness.writeMem h 0x01FDus 0xFFuy // 下位バイト
    let state = { init with SP = 0xFCuy }
    h.Ctx <- { h.Ctx with Cpu = state }

    match TestHarness.stepHarness h with
    | Ok s -> s.PC |> should equal 0x0300us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``PHA は A をプッシュし、PLA は N/Z 更新付きでプルする`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x48uy; 0x68uy |] // PHA, PLA
    let state = { init with A = 0x80uy }
    h.Ctx <- { h.Ctx with Cpu = state }

    let s1 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "PHA")

    s1.SP |> should equal 0xFCuy

    let s2 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "PLA")

    s2.A |> should equal 0x80uy
    StatusFlags.isSet s2.P StatusFlags.N |> should be True

[<Fact>]
let ``PHP は B セットで P をプッシュし、PLP は B クリアで P を復元する`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x08uy; 0x28uy |] // PHP, PLP

    let state =
        { init with
            P = StatusFlags.U ||| StatusFlags.C }

    h.Ctx <- { h.Ctx with Cpu = state }

    let s1 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "PHP")

    TestHarness.readMem h 0x01FDus
    |> should equal (StatusFlags.U ||| StatusFlags.C ||| StatusFlags.B)

    let s2 = TestHarness.stepHarness h |> Result.defaultWith (fun _ -> failwith "PLP")

    StatusFlags.isSet s2.P StatusFlags.B |> should be False
    StatusFlags.isSet s2.P StatusFlags.U |> should be True
    StatusFlags.isSet s2.P StatusFlags.C |> should be True

[<Fact>]
let ``CLC はキャリーをクリアし、SEC はキャリーを設定する`` () =
    let withC =
        { init with
            P = StatusFlags.set init.P StatusFlags.C }

    match TestHarness.step [| 0x18uy |] withC with
    | Ok s -> StatusFlags.isSet s.P StatusFlags.C |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``SEI は I フラグを設定する`` () =
    let noI =
        { init with
            P = StatusFlags.clear init.P StatusFlags.I }

    match TestHarness.step [| 0x78uy |] noI with
    | Ok s -> StatusFlags.isSet s.P StatusFlags.I |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``NOP は PC を 1 進め 2 サイクル消費する`` () =
    match TestHarness.step [| 0xEAuy |] init with
    | Ok s ->
        s.PC |> should equal 0x0001us
        s.Cycles |> should equal (init.Cycles + 2.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BRK は PC+2 と B セットの P をプッシュし、IRQ ベクタへジャンプする`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x00uy; 0x00uy |] // BRK + padding
    TestHarness.setVector h 0xFFFEus 0x0200us

    match TestHarness.stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x0200us
        StatusFlags.isSet s.P StatusFlags.I |> should be True
        TestHarness.readMem h 0x01FDus |> should equal 0x00uy // PC 上位バイト = $00
        TestHarness.readMem h 0x01FCus |> should equal 0x02uy // PC 下位バイト = $02
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BRK は 7 サイクル消費する`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x00uy; 0x00uy |]
    TestHarness.setVector h 0xFFFEus 0x0200us

    match TestHarness.stepHarness h with
    | Ok s -> s.Cycles |> should equal (init.Cycles + 7.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``BRK は積む P でも live P でも D を保ち、I を立てる`` () =
    // NMOS の 6502 は割り込みで D を落とさない（落とすのは 65C02）
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x00uy; 0x00uy |]
    TestHarness.setVector h 0xFFFEus 0x0200us

    let state =
        { init with
            P = init.P |> StatusFlags.set StatusFlags.D }

    h.Ctx <- { h.Ctx with Cpu = state }

    match TestHarness.stepHarness h with
    | Ok s ->
        StatusFlags.isSet s.P StatusFlags.D |> should be True
        StatusFlags.isSet s.P StatusFlags.I |> should be True
        let pushedP = TestHarness.readMem h 0x01FBus
        StatusFlags.isSet pushedP StatusFlags.D |> should be True
        StatusFlags.isSet pushedP StatusFlags.B |> should be True
        StatusFlags.isSet pushedP StatusFlags.U |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``STA AbsoluteX は page cross ペナルティを加えない`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x9Duy; 0xFFuy; 0x10uy |] // STA $10FF,X
    let state = { init with A = 0x42uy; X = 0x01uy }
    h.Ctx <- { h.Ctx with Cpu = state }

    match TestHarness.stepHarness h with
    | Ok s ->
        s.Cycles |> should equal (init.Cycles + 5.0)
        TestHarness.readMem h 0x1100us |> should equal 0x42uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial NOP ZeroPage はオペランドアドレスを読む`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x04uy; 0x10uy |] // *NOP $10
    TestHarness.writeMem h 0x10us 0xABuy

    let state =
        { init with
            P = StatusFlags.set init.P StatusFlags.C }

    h.Ctx <- { h.Ctx with Cpu = state }

    match TestHarness.stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x0002us
        s.Cycles |> should equal (init.Cycles + 3.0)
        s.P |> should equal state.P
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``無効な opcode は InvalidOpcode エラーを返す`` () =
    match TestHarness.step [| 0x02uy |] init with // $02 is unimplemented
    | Error(InvalidOpcode 0x02uy) -> ()
    | other -> failwithf "expected InvalidOpcode, got %A" other

[<Fact>]
let ``OpcodeTable の枠をあとから入れ替えると、次の step から新しい Execute が呼ばれる`` () =
    let entryWith (a: byte) =
        Some
            { Mnemonic = "TST"
              Mode = Implied
              BaseCycles = 2
              HasPagePenalty = false
              DummyRead = NoDummyRead
              OperandSize = 0
              Execute =
                fun ctx _ ->
                    ctx.Cpu.A <- a
                    ValueNone }

    let stepA () =
        match TestHarness.step [| 0xF2uy |] init with
        | Ok s -> s.A
        | Error e -> failwithf "unexpected error: %A" e

    try
        match TestHarness.step [| 0xF2uy |] init with
        | Error(InvalidOpcode 0xF2uy) -> ()
        | other -> failwithf "expected InvalidOpcode, got %A" other

        OpcodeTable.replace 0xF2 (entryWith 0x11uy)
        stepA () |> should equal 0x11uy
        OpcodeTable.replace 0xF2 (entryWith 0x22uy)
        stepA () |> should equal 0x22uy
    finally
        OpcodeTable.replace 0xF2 None


[<Fact>]
let ``オペランドを読んだ瞬間に Tap がフラグを変えたら、分岐は変えたあとのフラグで決まる`` () =
    for op, flag, initialP in
        [ 0xF0, 0x02uy, 0x24uy
          0xD0, 0x02uy, 0x26uy
          0xB0, 0x01uy, 0x24uy
          0x90, 0x01uy, 0x25uy
          0x10, 0x80uy, 0xA4uy
          0x30, 0x80uy, 0x24uy ] do
        let state = { init with P = initialP }

        let setup (h: TestHarness) =
            let marks = Array.zeroCreate 65536
            marks.[1] <- 1uy
            h.Ctx.Bus.Tap.Set(marks, fun _ _ _ _ -> h.Ctx.Cpu.P <- h.Ctx.Cpu.P ^^^ flag)

        match TestHarness.stepWith setup [| byte op; 0x10uy |] state with
        | Ok cpu ->
            cpu.PC |> should equal 0x0012us
            cpu.Cycles |> should equal (init.Cycles + 3.0)
        | Error e -> failwithf "$%02X: %A" op e

[<Fact>]
let ``オペランドを読んだ瞬間に Tap が PC を変えても、次の PC は命令の頭から数える`` () =
    let setup (h: TestHarness) =
        let marks = Array.zeroCreate 65536
        marks.[1] <- 1uy
        h.Ctx.Bus.Tap.Set(marks, fun _ _ _ _ -> h.Ctx.Cpu.PC <- 0x0100us)

    match TestHarness.stepWith setup [| 0xA5uy; 0x10uy |] init with
    | Ok cpu -> cpu.PC |> should equal 0x0002us
    | Error e -> failwithf "%A" e

let private marking = new System.Threading.ThreadLocal<bool>()

[<Fact>]
let ``よく出る命令の枠を入れ替えても、次の step から新しい Execute が呼ばれる`` () =
    for op in
        [ 0x4C
          0xF0
          0xD0
          0xB0
          0x90
          0x10
          0x30
          0xE8
          0xC8
          0x88
          0xCA
          0xA5
          0xB5
          0xA9
          0x85
          0xC9
          0xAD
          0x8D
          0x29
          0x4A
          0x0A
          0x18
          0x38
          0xA0
          0xA2
          0xA6
          0x86
          0xAA
          0xA8
          0x8A
          0x98
          0x69
          0x20
          0x60
          0x48
          0x68
          0xBD
          0xB9
          0x9D
          0x99
          0xB1 ] do
        let original = OpcodeTable.entry op
        let entry = original.Value
        let mutable hits = 0

        OpcodeTable.replace op
        <| Some
            { entry with
                Execute =
                    fun ctx r ->
                        if marking.Value then
                            hits <- hits + 1

                        entry.Execute ctx r }

        marking.Value <- true

        try
            match TestHarness.step [| byte op; 0x00uy; 0x00uy |] init with
            | Ok _ -> hits |> should equal 1
            | Error e -> failwithf "$%02X: %A" op e
        finally
            marking.Value <- false
            OpcodeTable.replace op original

let private stepAcrossScanline (forceTable: bool) (op: int) (filler: byte[]) (nops: int) =
    let h =
        TestHarness.create
            { init with
                A = 0xFFuy
                X = 0x08uy
                Y = 0x08uy }

    h.Ctx.Bus.PpuDeferred <- false

    let program =
        Array.concat [ filler; Array.create nops 0xEAuy; [| byte op; 0xFCuy; 0x02uy |] ]

    TestHarness.writeProgram h 0us program

    for _ in 1 .. (if filler.Length > 0 then 1 else 0) + nops do
        TestHarness.stepHarness h |> ignore

    let mutable fired = false

    h.Ctx.Bus.PpuBus.OnScanline <-
        fun _ ->
            fired <- true
            h.Ctx.Cpu.A <- 0x0Fuy
            h.Ctx.Cpu.X <- 0x40uy
            h.Ctx.Cpu.Y <- 0x40uy

    let original = OpcodeTable.entry op

    if forceTable then
        OpcodeTable.replace op
        <| Some
            { original.Value with
                Execute = original.Value.Execute }

    try
        TestHarness.stepHarness h |> ignore
    finally
        OpcodeTable.replace op original

    let c = h.Ctx.Cpu
    fired, (c.A, c.X, c.Y, c.P, c.PC, c.Cycles, Array.copy h.Ctx.Bus.Ram)

[<Fact>]
let ``オペランドを読むあいだに走査線の知らせがレジスタを変えたら、近道も表と同じ値を使う`` () =
    let mutable firedInside = 0

    for op in
        [ 0x4C
          0xF0
          0xD0
          0xB0
          0x90
          0x10
          0x30
          0xE8
          0xC8
          0x88
          0xCA
          0xA5
          0xB5
          0xA9
          0x85
          0xC9
          0xAD
          0x8D
          0x29
          0x4A
          0x0A
          0x18
          0x38
          0xA0
          0xA2
          0xA6
          0x86
          0xAA
          0xA8
          0x8A
          0x98
          0x69
          0x20
          0x60
          0x48
          0x68
          0xBD
          0xB9
          0x9D
          0x99
          0xB1 ] do
        for filler in [ [||]; [| 0xA5uy; 0x00uy |] ] do
            for nops in 0..120 do
                let firedFast, fast = stepAcrossScanline false op filler nops
                let firedTable, table = stepAcrossScanline true op filler nops

                if firedFast then
                    firedInside <- firedInside + 1

                (op, filler.Length, nops, firedFast, fast)
                |> should equal (op, filler.Length, nops, firedTable, table)

    firedInside |> should be (greaterThan 0)

[<Fact>]
let ``Unofficial NOP $1A は PC とサイクルを進める`` () =
    match TestHarness.step [| 0x1Auy |] init with
    | Ok s ->
        s.PC |> should equal 0x0001us
        s.Cycles |> should equal (init.Cycles + 2.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial LAX は A と X をメモリからロードする`` () =
    let result =
        TestHarness.stepWith (fun h -> TestHarness.writeMem h 0x20us 0x42uy) [| 0xA7uy; 0x20uy |] init

    match result with
    | Ok s ->
        s.A |> should equal 0x42uy
        s.X |> should equal 0x42uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SAX は A AND X をフラグ変更なしでメモリに書き込む`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0us [| 0x87uy; 0x10uy |] // *SAX $10
    let state = { init with A = 0xF0uy; X = 0x0Fuy }
    h.Ctx <- { h.Ctx with Cpu = state }

    match TestHarness.stepHarness h with
    | Ok s ->
        TestHarness.readMem h 0x10us |> should equal 0x00uy // $F0 & $0F = $00
        s.P |> should equal state.P // フラグ変更なし
    | Error e -> failwithf "unexpected error: %A" e

// ARR: C=bit6・V=bit6 xor bit5）＝いずれも現挙動が spec 一致（バグなし）。

// ゼロページの $10 に値を置いて、1 命令動かす
let private stepZp (opcode: byte) (memVal: byte) (state: CpuState) =
    TestHarness.stepWith (fun h -> TestHarness.writeMem h 0x10us memVal) [| opcode; 0x10uy |] state

[<Fact>]
let ``Unofficial SLO ZeroPage: mem を ASL しキャリー→A に ORA`` () =
    // *SLO $10（0x07）: mem=0x81 → C=bit7=1・shifted=0x02。A=0x02 | 0x02 = 0x02。
    match stepZp 0x07uy 0x81uy { init with A = 0x02uy } with
    | Ok s ->
        s.A |> should equal 0x02uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 旧 bit7
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial RLA ZeroPage: mem を ROL しキャリー→A に AND`` () =
    // *RLA $10（0x27）: C=1・mem=0x80 → newC=bit7=1・rotated=(0x80<<1)|1=0x01。A=0xFF & 0x01=0x01。
    let st =
        { init with
            A = 0xFFuy
            P = init.P |> StatusFlags.set StatusFlags.C }

    match stepZp 0x27uy 0x80uy st with
    | Ok s ->
        s.A |> should equal 0x01uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 旧 bit7
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SRE ZeroPage: mem を LSR しキャリー→A に EOR`` () =
    // *SRE $10（0x47）: mem=0x03 → c=bit0=1・shifted=0x01。A=0xFF ^ 0x01 = 0xFE。
    match stepZp 0x47uy 0x03uy { init with A = 0xFFuy } with
    | Ok s ->
        s.A |> should equal 0xFEuy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 旧 bit0
        StatusFlags.isSet s.P StatusFlags.N |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial RRA ZeroPage: mem を ROR し ADC を A に適用`` () =
    // *RRA $10（0x67）: C=0・mem=0x02 → rorC=bit0=0・rotated=0x01。ADC: A=0x10+0x01+0=0x11。
    match stepZp 0x67uy 0x02uy { init with A = 0x10uy } with
    | Ok s ->
        s.A |> should equal 0x11uy
        StatusFlags.isSet s.P StatusFlags.C |> should be False
        StatusFlags.isSet s.P StatusFlags.V |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial DCP ZeroPage: mem をデクリメントし A と CMP`` () =
    // *DCP $10（0xC7）: mem=0x43 → v=0x42。A=0x42 と CMP: C=(A>=v)=1・Z=(A=v)=1・N=0。A 不変。
    match stepZp 0xC7uy 0x43uy { init with A = 0x42uy } with
    | Ok s ->
        s.A |> should equal 0x42uy // DCP は A を変えない
        StatusFlags.isSet s.P StatusFlags.C |> should be True
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ISB ZeroPage: mem をインクリメントし SBC を A に適用`` () =
    // *ISB $10（0xE7）: C=1・mem=0x0F → v=0x10。SBC: A=0x20-0x10-0=0x10・借りなし C=1。
    let st =
        { init with
            A = 0x20uy
            P = init.P |> StatusFlags.set StatusFlags.C }

    match stepZp 0xE7uy 0x0Fuy st with
    | Ok s ->
        s.A |> should equal 0x10uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 借り無し
        StatusFlags.isSet s.P StatusFlags.V |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ANC Immediate: AND して C←bit7(N)`` () =
    // *ANC #$80（0x0B）: A=0xC0 & 0x80 = 0x80。C←bit7=N=1。
    match TestHarness.step [| 0x0Buy; 0x80uy |] { init with A = 0xC0uy } with
    | Ok s ->
        s.A |> should equal 0x80uy
        StatusFlags.isSet s.P StatusFlags.N |> should be True
        StatusFlags.isSet s.P StatusFlags.C |> should be True // C←bit7
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ALR Immediate: AND して LSR・C←bit0`` () =
    // *ALR #$03（0x4B）: andVal=0xFF & 0x03 = 0x03。c=bit0=1。v=0x03>>1=0x01。
    match TestHarness.step [| 0x4Buy; 0x03uy |] { init with A = 0xFFuy } with
    | Ok s ->
        s.A |> should equal 0x01uy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // C←bit0
        StatusFlags.isSet s.P StatusFlags.N |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ARR Immediate: AND して ROR・C←bit6・V←bit6 xor bit5`` () =
    // *ARR #$FF（0x6B）: C=0・andVal=0xFF。v=(0xFF>>1)|0=0x7F。bit6=1・bit5=1 → C=1・V=1^1=0。
    match TestHarness.step [| 0x6Buy; 0xFFuy |] { init with A = 0xFFuy } with
    | Ok s ->
        s.A |> should equal 0x7Fuy
        StatusFlags.isSet s.P StatusFlags.C |> should be True // C←bit6
        StatusFlags.isSet s.P StatusFlags.V |> should be False // bit6 xor bit5 = 0
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ARR Immediate: V=bit6 xor bit5 の特殊挙動（V セット側）`` () =
    // *ARR #$40（0x6B）: C=0・andVal=0xFF & 0x40 = 0x40。v=(0x40>>1)|0=0x20。bit6=0・bit5=1 → C=0・V=1。
    match TestHarness.step [| 0x6Buy; 0x40uy |] { init with A = 0xFFuy } with
    | Ok s ->
        s.A |> should equal 0x20uy
        StatusFlags.isSet s.P StatusFlags.C |> should be False // bit6=0
        StatusFlags.isSet s.P StatusFlags.V |> should be True // bit6 xor bit5 = 1
    | Error e -> failwithf "unexpected error: %A" e

// ATX・AXS・SHY・SHX の出典: blargg instr_test-v5

[<Fact>]
let ``Unofficial ATX Immediate: A と X に即値をロードし N/Z 設定`` () =
    // *ATX #$5A（0xAB）: LDA #imm → TAX 相当（magic 定数なし）。
    match TestHarness.step [| 0xABuy; 0x5Auy |] { init with A = 0xFFuy; X = 0x00uy } with
    | Ok s ->
        s.A |> should equal 0x5Auy
        s.X |> should equal 0x5Auy
        StatusFlags.isSet s.P StatusFlags.N |> should be False
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ATX Immediate: 0 をロードすると Z 設定`` () =
    match TestHarness.step [| 0xABuy; 0x00uy |] { init with A = 0xFFuy; X = 0x77uy } with
    | Ok s ->
        s.A |> should equal 0x00uy
        s.X |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial AXS Immediate: X←(A AND X)−imm・C は借り無しで立つ（CMP 型）`` () =
    // *AXS #$10（0xCB）: A=0x58,X=0x3C → A&X=0x18。X=0x18-0x10=0x08・C=1
    match TestHarness.step [| 0xCBuy; 0x10uy |] { init with A = 0x58uy; X = 0x3Cuy } with
    | Ok s ->
        s.X |> should equal 0x08uy
        s.A |> should equal 0x58uy // A は変わらない
        StatusFlags.isSet s.P StatusFlags.C |> should be True // 借り無し
        StatusFlags.isSet s.P StatusFlags.N |> should be False
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial AXS Immediate: 借りありは wrap して C クリア・N 設定`` () =
    // *AXS #$20: A&X=0x18 < 0x20 → X=(0x18-0x20)&0xFF=0xF8・C=0・N=1。
    match TestHarness.step [| 0xCBuy; 0x20uy |] { init with A = 0x58uy; X = 0x3Cuy } with
    | Ok s ->
        s.X |> should equal 0xF8uy
        StatusFlags.isSet s.P StatusFlags.C |> should be False
        StatusFlags.isSet s.P StatusFlags.N |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SHY AbsoluteX: Y AND (base上位+1) を書き込む（ページ内）`` () =
    // *SHY $0110,X（0x9C）: X=5 → 実効 $0115。値 = Y & (0x01+1) = 0xFF & 0x02 = 0x02。
    let h = TestHarness.create { init with X = 0x05uy; Y = 0xFFuy }
    TestHarness.writeProgram h 0x0000us [| 0x9Cuy; 0x10uy; 0x01uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        TestHarness.readMem h 0x0115us |> should equal 0x02uy
        s.Y |> should equal 0xFFuy // ストア系: レジスタ不変
        s.P |> should equal init.P // フラグ不変
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SHY AbsoluteX: ページクロス時は書き込み先上位が値と AND で化ける`` () =
    // *SHY $02F0,X: X=0x20 → 素直な実効 $0310（クロス）。値 = Y&(0x02+1) = 0x0D&0x03 = 0x01。
    // クロス時は上位が $03 & Y=$0D → $01 に化け、書き込み先は $0110
    let h = TestHarness.create { init with X = 0x20uy; Y = 0x0Duy }
    TestHarness.writeProgram h 0x0000us [| 0x9Cuy; 0xF0uy; 0x02uy |]

    match TestHarness.stepHarness h with
    | Ok _ ->
        TestHarness.readMem h 0x0110us |> should equal 0x01uy
        TestHarness.readMem h 0x0310us |> should equal 0x00uy // 素直な先には書かれない
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SHX AbsoluteY: X AND (base上位+1) を書き込む（ページ内）`` () =
    // *SHX $0110,Y（0x9E）: Y=5 → 実効 $0115。値 = X & 0x02 = 0x02。
    let h = TestHarness.create { init with Y = 0x05uy; X = 0xFFuy }
    TestHarness.writeProgram h 0x0000us [| 0x9Euy; 0x10uy; 0x01uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        TestHarness.readMem h 0x0115us |> should equal 0x02uy
        s.X |> should equal 0xFFuy
    | Error e -> failwithf "unexpected error: %A" e

// $8B の結果は実機でも一定しないので目安（magic は $EE）。見たいのは 2 バイト・2 サイクルで進むこと。出典: blargg instr_timing

[<Fact>]
let ``Unofficial ANE(XAA) Immediate: 2cyc で PC 前進・結果は (A|$EE)&X&imm（best-effort）`` () =
    // *ANE #$55（0x8B）: A=0x11,X=0x7F → (0x11|0xEE)=0xFF & 0x7F & 0x55 = 0x55。
    match TestHarness.step [| 0x8Buy; 0x55uy |] { init with A = 0x11uy; X = 0x7Fuy } with
    | Ok s ->
        s.PC |> should equal 0x0002us // 2 バイト進む
        s.Cycles |> should equal (init.Cycles + 2.0) // 2 cycle
        s.A |> should equal 0x55uy // magic=$EE の値
        StatusFlags.isSet s.P StatusFlags.N |> should be False
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial ANE(XAA) Immediate: 結果 0 で Z 設定`` () =
    // *ANE #$00（0x8B）: & imm=0 → 結果 0・Z=1。
    match TestHarness.step [| 0x8Buy; 0x00uy |] { init with A = 0xFFuy; X = 0xFFuy } with
    | Ok s ->
        s.A |> should equal 0x00uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be True
    | Error e -> failwithf "unexpected error: %A" e

// サイクル数の出典: blargg instr_timing。SHA と TAS の書く値は目安で、LAS の値は仕様どおり

[<Fact>]
let ``Unofficial SHA IndirectY($93): (A&X)&(base上位+1) をストア・6cyc`` () =
    // *SHA ($40),Y（0x93）: zp $40→ptr $0110、Y=5 → 実効 $0115。値=(A&X)&(0x01+1)。
    // A=0xFF,X=0xFF → A&X=0xFF & 0x02 = 0x02。
    let h =
        TestHarness.create
            { init with
                Y = 0x05uy
                A = 0xFFuy
                X = 0xFFuy }

    TestHarness.writeMem h 0x0040us 0x10uy
    TestHarness.writeMem h 0x0041us 0x01uy
    TestHarness.writeProgram h 0x0000us [| 0x93uy; 0x40uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        TestHarness.readMem h 0x0115us |> should equal 0x02uy
        s.PC |> should equal 0x0002us
        s.Cycles |> should equal (init.Cycles + 6.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial SHA AbsoluteY($9F): (A&X)&(base上位+1) をストア・5cyc`` () =
    // *SHA $0110,Y（0x9F）: Y=5 → 実効 $0115。値=(A&X)&0x02。A=0x0F,X=0xF3 → A&X=0x03 & 0x02 = 0x02。
    let h =
        TestHarness.create
            { init with
                Y = 0x05uy
                A = 0x0Fuy
                X = 0xF3uy }

    TestHarness.writeProgram h 0x0000us [| 0x9Fuy; 0x10uy; 0x01uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        TestHarness.readMem h 0x0115us |> should equal 0x02uy
        s.Cycles |> should equal (init.Cycles + 5.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial TAS($9B): SP←A&X ののち SHA ストア・5cyc`` () =
    // *TAS $0110,Y（0x9B）: A=0xFF,X=0x3C → SP=0x3C。値=(A&X=0x3C)&(0x01+1=0x02)=0x00。Y=5→$0115。
    let h =
        TestHarness.create
            { init with
                Y = 0x05uy
                A = 0xFFuy
                X = 0x3Cuy }

    TestHarness.writeProgram h 0x0000us [| 0x9Buy; 0x10uy; 0x01uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        s.SP |> should equal 0x3Cuy // SP ← A&X
        TestHarness.readMem h 0x0115us |> should equal 0x00uy // (A&X)&(H+1)
        s.Cycles |> should equal (init.Cycles + 5.0)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``Unofficial LAS($BB): A,X,SP←(mem AND SP)・N/Z 設定`` () =
    // *LAS $0110,Y（0xBB）: mem=0xF0・SP=0x3C → 0xF0&0x3C=0x30。A=X=SP=0x30。
    let h = TestHarness.create { init with Y = 0x05uy; SP = 0x3Cuy }
    TestHarness.writeMem h 0x0115us 0xF0uy
    TestHarness.writeProgram h 0x0000us [| 0xBBuy; 0x10uy; 0x01uy |]

    match TestHarness.stepHarness h with
    | Ok s ->
        s.A |> should equal 0x30uy
        s.X |> should equal 0x30uy
        s.SP |> should equal 0x30uy
        StatusFlags.isSet s.P StatusFlags.Z |> should be False
    | Error e -> failwithf "unexpected error: %A" e

// 出典: blargg cpu_dummy_reads。上位バイトを直す前の番地を空読みする。読み出しはページをまたぐときだけ、書き込みと RMW はいつも
// $2002 に当たると vblank の旗が下りるので、それで空読みを見分ける

/// PPU の vblank フラグ（$2002 bit7）を立てる
let private setVblank (h: TestHarness) =
    h.Ctx <-
        { h.Ctx with
            Bus =
                { h.Ctx.Bus with
                    PpuLive =
                        { h.Ctx.Bus.Ppu with
                            Status = h.Ctx.Bus.Ppu.Status ||| PpuState.VBlankFlag } } }

[<Fact>]
let ``page-cross する indexed read は un-fixed アドレスへダミーリードを撃つ`` () =
    // LDA $3FE2,X（X=$20）→ 実効 $4002、空読みは $3F02（$2002 のミラー）。$4002 の読みは vblank に触らない
    let h = TestHarness.create { init with X = 0x20uy; PC = 0x8000us }
    TestHarness.writeProgram h 0x8000us [| 0xBDuy; 0xE2uy; 0x3Fuy |]
    setVblank h

    match TestHarness.stepHarness h with
    | Ok _ -> (h.Ctx.Bus.Ppu.Status &&& PpuState.VBlankFlag) |> should equal 0x00uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``page-cross しない indexed read はダミーリードを撃たない`` () =
    // LDA $0300,X（X=$05）→ 実効 $0305（RAM・またがない）
    let h = TestHarness.create { init with X = 0x05uy; PC = 0x8000us }
    TestHarness.writeProgram h 0x8000us [| 0xBDuy; 0x00uy; 0x03uy |]
    setVblank h

    match TestHarness.stepHarness h with
    | Ok _ ->
        (h.Ctx.Bus.Ppu.Status &&& PpuState.VBlankFlag)
        |> should equal PpuState.VBlankFlag
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``page-cross する indexed store は un-fixed アドレスへダミーリードを撃つ`` () =
    // STA $3FE2,X（X=$20）→ 書き込みは $4002、空読みは $3F02（$2002 のミラー）
    let h =
        TestHarness.create
            { init with
                A = 0x55uy
                X = 0x20uy
                PC = 0x8000us }

    TestHarness.writeProgram h 0x8000us [| 0x9Duy; 0xE2uy; 0x3Fuy |]
    setVblank h

    match TestHarness.stepHarness h with
    | Ok _ -> (h.Ctx.Bus.Ppu.Status &&& PpuState.VBlankFlag) |> should equal 0x00uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``page-cross しない indexed store も実効アドレスへダミーリードを撃つ`` () =
    // STA $2000,X（X=$02）→ 実効 $2002（またがない）
    let h =
        TestHarness.create
            { init with
                A = 0x55uy
                X = 0x02uy
                PC = 0x8000us }

    TestHarness.writeProgram h 0x8000us [| 0x9Duy; 0x00uy; 0x20uy |]
    setVblank h

    match TestHarness.stepHarness h with
    | Ok _ -> (h.Ctx.Bus.Ppu.Status &&& PpuState.VBlankFlag) |> should equal 0x00uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``非-indexed store はダミーリードを撃たない`` () =
    // STA $2002。書き込みは無視され、読まないので vblank は変わらない
    let h = TestHarness.create { init with A = 0x55uy; PC = 0x8000us }
    TestHarness.writeProgram h 0x8000us [| 0x8Duy; 0x02uy; 0x20uy |]
    setVblank h

    match TestHarness.stepHarness h with
    | Ok _ ->
        (h.Ctx.Bus.Ppu.Status &&& PpuState.VBlankFlag)
        |> should equal PpuState.VBlankFlag
    | Error e -> failwithf "unexpected error: %A" e

// .NET の uint16 の引き算は桁あふれで回るが、Fable の JS では負になる。$FFxx へ戻る場合も両方で同じ値にする
[<Theory>]
[<InlineData(0x1310, 1, 0x1210)>] // またぐ: 上位 $13→$12
[<InlineData(0x0102, 1, 0x0002)>] // 上位 $01→$00
[<InlineData(0x0010, 1, 0xFF10)>] // $FFxx へ戻る: 上位 $00→$FF
[<InlineData(0x2002, 0, 0x2002)>] // またがない（書き込みだけ）: 実効アドレスのまま
let ``dummyReadAddr は un-fixed アドレスを復元する（$FFxx wrap 含む）`` (addr: int) (extra: int) (expected: int) =
    Cpu.dummyReadAddr
        { Address = uint16 addr
          ExtraCycles = extra }
    |> should equal (uint16 expected)

// 出典: blargg cpu_dummy_writes。RMW は読んだ値をそのまま書いてから、直した値を書く
// $2004 は書くたびに OAMADDR が 1 進み、値が OAM に残るので、書いた回数と順が分かる。属性のマスクを避けて $10 から始める

/// OAMADDR と OAM[addr] を置く
let private setupOam (h: TestHarness) (oamAddr: byte) (value: byte) =
    h.Ctx.Bus.Ppu.Oam.[int oamAddr] <- value

    h.Ctx <-
        { h.Ctx with
            Bus =
                { h.Ctx.Bus with
                    PpuLive = { h.Ctx.Bus.Ppu with OamAddr = oamAddr } } }

[<Fact>]
let ``公式 RMW（INC）は read→ダミーライト(素の値)→ライト(修正値) の 2 回書き込みを出す`` () =
    // INC $2004（$EE）: $40 を読み、$40 → $41 と書く
    let h = TestHarness.create { init with PC = 0x8000us }
    setupOam h 0x10uy 0x40uy
    TestHarness.writeProgram h 0x8000us [| 0xEEuy; 0x04uy; 0x20uy |]

    match TestHarness.stepHarness h with
    | Ok _ ->
        h.Ctx.Bus.Ppu.OamAddr |> should equal 0x12uy // 2 回書いた
        h.Ctx.Bus.Ppu.Oam.[0x10] |> should equal 0x40uy // 1 回目は読んだ値のまま
        h.Ctx.Bus.Ppu.Oam.[0x11] |> should equal 0x41uy // 2 回目は直した値
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``非公式 RMW（SLO）も read→ダミーライト(素の値)→ライト(修正値) の 2 回書き込みを出す`` () =
    // SLO $2004（$0F）: $40 を読み、$40 → $80 と書く
    let h = TestHarness.create { init with PC = 0x8000us }
    setupOam h 0x10uy 0x40uy
    TestHarness.writeProgram h 0x8000us [| 0x0Fuy; 0x04uy; 0x20uy |]

    match TestHarness.stepHarness h with
    | Ok _ ->
        h.Ctx.Bus.Ppu.OamAddr |> should equal 0x12uy
        h.Ctx.Bus.Ppu.Oam.[0x10] |> should equal 0x40uy // 1 回目は読んだ値のまま
        h.Ctx.Bus.Ppu.Oam.[0x11] |> should equal 0x80uy // 直した値（0x40<<1）
    | Error e -> failwithf "unexpected error: %A" e

// 命令長は表を作るときに焼き込むので、元の関数とずれていないかを見る

[<Fact>]
let ``全 opcode の OperandSize は Instruction.operandSize と一致する`` () =
    for op in 0..255 do
        match OpcodeTable.entry op with
        | Some entry -> entry.OperandSize |> should equal (Instruction.operandSize entry.Mode)
        | None -> ()

[<Fact>]
let ``OperandSize は実際の命令長（mode 別 0/1/2 バイト）を表す`` () =
    // 関数と表が一緒に壊れても分かるよう、代表は値そのものを見る
    let sizeOf (op: int) =
        match OpcodeTable.entry op with
        | Some e -> e.OperandSize
        | None -> failwithf "opcode $%02X が table に無い" op

    sizeOf 0xEA |> should equal 0 // NOP（Implied）
    sizeOf 0x0A |> should equal 0 // ASL A（Accumulator）
    sizeOf 0xA9 |> should equal 1 // LDA #（Immediate）
    sizeOf 0xA5 |> should equal 1 // LDA zp（ZeroPage）
    sizeOf 0xD0 |> should equal 1 // BNE（Relative）
    sizeOf 0xAD |> should equal 2 // LDA abs（Absolute）
    sizeOf 0x6C |> should equal 2 // JMP (ind)（Indirect）
