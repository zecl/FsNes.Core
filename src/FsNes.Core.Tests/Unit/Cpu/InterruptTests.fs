module FsNes.Core.Tests.Unit.Cpu.InterruptTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

let private pushedP (p: byte) (breakFlag: bool) =
    // NMOS の 6502 は割り込みで D を落とさない（落とすのは 65C02）
    let cleared = p &&& ~~~StatusFlags.B

    if breakFlag then
        cleared ||| StatusFlags.B ||| StatusFlags.U
    else
        cleared ||| StatusFlags.U

// stepContext は、うまくいくと ValueNone を返し、ctx をその場で書き換える
let private stepHarness (h: TestHarness) =
    match Cpu.stepContext h.Ctx with
    | ValueNone -> Ok h.Ctx.Cpu
    | ValueSome e -> Error e

[<Fact>]
let ``RESET はベクタから PC をロードしスタックを変更しない`` () =
    let h = TestHarness.create CpuState.initial
    TestHarness.setVector h Interrupt.VectorReset 0xC000us

    let ctx' = Interrupt.reset h.Ctx
    let state = ctx'.Cpu

    state.PC |> should equal 0xC000us
    state.SP |> should equal 0xFDuy
    state.P |> should equal (StatusFlags.U ||| StatusFlags.I)
    state.Cycles |> should equal Interrupt.ResetCycles
    state.NmiPending |> should be False
    state.IrqPending |> should be False
    TestHarness.stackByte h 0xFDuy |> should equal 0uy

[<Fact>]
let ``NMI は I フラグがセットでも処理される`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0500us
                P = StatusFlags.U ||| StatusFlags.I
                NmiPending = true }

    TestHarness.setVector h Interrupt.VectorNmi 0x9000us

    match stepHarness h with
    | Ok s -> s.PC |> should equal 0x9000us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``NMI は PC と B クリアの P をプッシュしてからベクタへジャンプする`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0300us
                P = StatusFlags.U ||| StatusFlags.I ||| StatusFlags.C
                Cycles = 100.0 }

    TestHarness.setVector h Interrupt.VectorNmi 0x8000us

    h.Ctx <-
        { h.Ctx with
            Cpu = Cpu.requestNmi h.Ctx.Cpu }

    let result = stepHarness h

    match result with
    | Ok s ->
        s.PC |> should equal 0x8000us
        StatusFlags.isSet s.P StatusFlags.I |> should be True
        s.Cycles |> should equal (100.0 + Interrupt.NmiCycles)
        s.SP |> should equal 0xFAuy

        TestHarness.stackByte h 0xFBuy
        |> should equal (pushedP (StatusFlags.U ||| StatusFlags.I ||| StatusFlags.C) false)

        TestHarness.stackByte h 0xFCuy |> should equal 0x00uy
        TestHarness.stackByte h 0xFDuy |> should equal 0x03uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``IRQ は I フラグがセットのとき無視される`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0200us
                P = StatusFlags.U ||| StatusFlags.I
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorIrq 0x6000us
    TestHarness.writeMem h 0x0200us 0xEAuy

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x0201us
        s.IrqPending |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``IRQ は I フラグがクリアのとき処理される`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0400us
                P = StatusFlags.U
                IrqPending = true
                Cycles = 50.0 }

    TestHarness.setVector h Interrupt.VectorIrq 0x6000us

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x6000us
        StatusFlags.isSet s.P StatusFlags.I |> should be True
        s.IrqPending |> should be False
        s.Cycles |> should equal (50.0 + Interrupt.IrqCycles)
        TestHarness.stackByte h 0xFBuy |> should equal (pushedP StatusFlags.U false)
        TestHarness.stackByte h 0xFCuy |> should equal 0x00uy
        TestHarness.stackByte h 0xFDuy |> should equal 0x04uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``CLI は IRQ を 1 命令遅延させる`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0300us
                P = StatusFlags.U ||| StatusFlags.I
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorIrq 0x7000us
    TestHarness.writeMem h 0x0300us 0x58uy
    TestHarness.writeMem h 0x0301us 0xEAuy
    TestHarness.writeMem h 0x0302us 0xEAuy

    let s1 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)

    s1.PC |> should equal 0x0301us
    StatusFlags.isSet s1.P StatusFlags.I |> should be False
    s1.IrqPending |> should be True

    let s2 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)
    s2.PC |> should equal 0x0302us

    let s3 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)
    s3.PC |> should equal 0x7000us

[<Fact>]
let ``CLI の次がどの速い命令でも、その命令のあとに IRQ が入る`` () =
    let ops =
        [ 0x4Cuy
          0xF0uy
          0xD0uy
          0xB0uy
          0x90uy
          0x10uy
          0x30uy
          0xE8uy
          0xC8uy
          0x88uy
          0xCAuy
          0xA5uy
          0xB5uy
          0xA9uy
          0x85uy
          0xC9uy
          0xADuy
          0x8Duy
          0x29uy
          0x4Auy
          0x0Auy
          0x18uy
          0x38uy
          0xA0uy
          0xA2uy
          0xA6uy
          0x86uy
          0xAAuy
          0xA8uy
          0x8Auy
          0x98uy
          0x69uy
          0x20uy
          0x60uy
          0x48uy
          0x68uy
          0xBDuy
          0xB9uy
          0x9Duy
          0x99uy
          0xB1uy ]

    for op in ops do
        let h =
            TestHarness.create
                { CpuState.initial with
                    PC = 0x0300us
                    P = StatusFlags.U ||| StatusFlags.I
                    IrqPending = true }

        TestHarness.setVector h Interrupt.VectorIrq 0x7000us
        TestHarness.writeMem h 0x0300us 0x58uy
        TestHarness.writeMem h 0x0301us op

        let s1 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)
        Assert.True((s1.PC = 0x0301us), $"{op:X2}: CLI の直後に PC={s1.PC:X4}")

        let s2 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)
        Assert.True((s2.PC <> 0x7000us), $"{op:X2}: 次の命令より先に IRQ が入った")
        Assert.Equal(0, s2.IrqDelay)

        let s3 = stepHarness h |> Result.defaultWith (fun e -> failwithf "%A" e)
        Assert.True((s3.PC = 0x7000us), $"{op:X2}: 次の命令のあとに PC={s3.PC:X4}")

[<Fact>]
let ``SEI は命令後も保留中の IRQ を処理する`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0400us
                P = StatusFlags.U
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorIrq 0x7100us
    TestHarness.writeMem h 0x0400us 0x78uy

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x7100us
        StatusFlags.isSet s.P StatusFlags.I |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``RTI は復元した I がクリアのとき保留中の IRQ を処理する`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0500us
                SP = 0xFAuy
                P = StatusFlags.U ||| StatusFlags.I
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorIrq 0x7200us
    TestHarness.writeMem h 0x01FBus 0x00uy
    TestHarness.writeMem h 0x01FCus 0x10uy
    TestHarness.writeMem h 0x01FDus 0x05uy
    TestHarness.writeMem h 0x0500us 0x40uy
    stepHarness h |> ignore

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x7200us
        StatusFlags.isSet s.P StatusFlags.I |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``releaseIrq は保留中の IRQ をクリアする`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0200us
                IrqPending = true }
        |> fun harness ->
            { harness with
                Ctx =
                    { harness.Ctx with
                        Cpu = Cpu.releaseIrq harness.Ctx.Cpu } }

    TestHarness.writeMem h 0x0200us 0xEAuy

    match stepHarness h with
    | Ok s -> s.PC |> should equal 0x0201us
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``NMI は両方保留のとき IRQ より優先される`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0100us
                P = StatusFlags.U
                NmiPending = true
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorNmi 0x8000us
    TestHarness.setVector h Interrupt.VectorIrq 0x6000us

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x8000us
        s.NmiPending |> should be False
        s.IrqPending |> should be True
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``RTI は割り込みスタックフレームから PC と P を復元する`` () =
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0200us
                SP = 0xFAuy }

    TestHarness.writeMem h 0x01FBus (StatusFlags.U ||| StatusFlags.C ||| StatusFlags.B)
    TestHarness.writeMem h 0x01FCus 0x34uy
    TestHarness.writeMem h 0x01FDus 0x12uy
    TestHarness.writeMem h 0x0200us 0x40uy

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x1234us
        StatusFlags.isSet s.P StatusFlags.C |> should be True
        StatusFlags.isSet s.P StatusFlags.B |> should be False
        StatusFlags.isSet s.P StatusFlags.U |> should be True
        s.SP |> should equal 0xFDuy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``NMI: SP が低いとき push はスタックページ内で wrap する`` () =
    // SP=$01 から 3 バイト積むと $0101 → $0100 → $01FF（SP: 01→00→FF→FE）
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x1234us
                SP = 0x01uy
                P = StatusFlags.U ||| StatusFlags.I ||| StatusFlags.C }

    TestHarness.setVector h Interrupt.VectorNmi 0x8000us

    match Interrupt.nmi h.Ctx with
    | Ok ctx' ->
        let s = ctx'.Cpu
        s.PC |> should equal 0x8000us
        s.SP |> should equal 0xFEuy // 01 → FE（3 バイト分）
        TestHarness.stackByte h 0x01uy |> should equal 0x12uy // PC hi
        TestHarness.stackByte h 0x00uy |> should equal 0x34uy // PC lo

        TestHarness.stackByte h 0xFFuy
        |> should equal (pushedP (StatusFlags.U ||| StatusFlags.I ||| StatusFlags.C) false)
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``NMI: 積む P は B クリア・U セット・D 保存／live P は I セットのみ他保存`` () =
    // P=$FF から入ると、積む P は B だけ落ちて $EF、live P は I がもう立っているので $FF のまま
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x2000us
                P = 0xFFuy }

    TestHarness.setVector h Interrupt.VectorNmi 0x9000us

    match Interrupt.nmi h.Ctx with
    | Ok ctx' ->
        let s = ctx'.Cpu
        TestHarness.stackByte h 0xFBuy |> should equal 0xEFuy
        s.P |> should equal 0xFFuy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``RESET: dirty な状態からでも A/X/Y=0・SP=$FD・P=U|I・pending クリアに揃う（clean slate）`` () =
    let h =
        TestHarness.create
            { A = 0x11uy
              X = 0x22uy
              Y = 0x33uy
              SP = 0x44uy
              PC = 0x1234us
              P = 0xFFuy
              Cycles = 999.0
              NmiPending = true
              IrqPending = true
              IrqDelay = 5
              IrqBypassMask = true }

    TestHarness.setVector h Interrupt.VectorReset 0xC000us

    let s = (Interrupt.reset h.Ctx).Cpu
    s.A |> should equal 0uy
    s.X |> should equal 0uy
    s.Y |> should equal 0uy
    s.SP |> should equal 0xFDuy
    s.PC |> should equal 0xC000us
    s.P |> should equal (StatusFlags.U ||| StatusFlags.I)
    s.Cycles |> should equal Interrupt.ResetCycles
    s.NmiPending |> should be False
    s.IrqPending |> should be False
    s.IrqDelay |> should equal 0
    s.IrqBypassMask |> should be False

[<Fact>]
let ``RESET: dirty な SP でもスタックへ書き込まない`` () =
    let h = TestHarness.create { CpuState.initial with SP = 0x44uy }

    TestHarness.setVector h Interrupt.VectorReset 0xC000us
    Interrupt.reset h.Ctx |> ignore
    TestHarness.stackByte h 0x44uy |> should equal 0uy
    TestHarness.stackByte h 0x43uy |> should equal 0uy
    TestHarness.stackByte h 0x45uy |> should equal 0uy

[<Fact>]
let ``service(breakFlag=true): 積む P は B セット／live P は I セットのみ他保存`` () =
    // BRK は積む P に B を立てるので、IRQ と見分けられる
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x3000us
                P = StatusFlags.U }

    TestHarness.setVector h Interrupt.VectorIrq 0xA000us

    match Interrupt.service h.Ctx Interrupt.VectorIrq true Interrupt.IrqCycles with
    | Ok ctx' ->
        let s = ctx'.Cpu
        s.PC |> should equal 0xA000us
        TestHarness.stackByte h 0xFBuy |> should equal (StatusFlags.U ||| StatusFlags.B)
        // U|I
        s.P |> should equal 0x24uy
    | Error e -> failwithf "unexpected error: %A" e

[<Fact>]
let ``SEI は I が既にセット済みなら保留中の IRQ を処理しない`` () =
    // 出典: blargg cpu_interrupts_v2 の 1-cli_latency。SEI のあとに 1 回 IRQ が入るのは、I=0 で SEI を実行したときだけ
    let h =
        TestHarness.create
            { CpuState.initial with
                PC = 0x0400us
                P = StatusFlags.U ||| StatusFlags.I // I はもう 1
                IrqPending = true }

    TestHarness.setVector h Interrupt.VectorIrq 0x7100us
    TestHarness.writeMem h 0x0400us 0x78uy // SEI

    match stepHarness h with
    | Ok s ->
        s.PC |> should equal 0x0401us // ハンドラに飛ばず次命令へ
        s.IrqBypassMask |> should be False
    | Error e -> failwithf "unexpected error: %A" e
