module FsNes.Core.Tests.Unit.Cpu.StepOverTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

let private init = CpuState.initial // PC=$0000, SP=$FD

[<Fact>]
let ``plan は現在の命令が JSR のとき return PC と entry SP を返す`` () =
    // $0000 が JSR。戻り先は $0003
    let peek (a: uint16) =
        if a = 0x0000us then StepOver.JsrOpcode else 0x00uy

    let cpu = { init with PC = 0x0000us; SP = 0xFDuy }

    StepOver.plan peek cpu |> should equal (Some(0x0003us, 0xFDuy))

[<Fact>]
let ``plan は現在の命令が JSR でないとき None を返す`` () =
    let peek (_: uint16) = 0xEAuy // NOP
    StepOver.plan peek init |> should equal (None: (uint16 * byte) option)

[<Fact>]
let ``shouldStop は return PC に到達してもスタックがまだ深いとき false`` () =
    // 戻り先の PC に来たが、まだサブルーチンの中
    let cpu = { init with PC = 0x0003us; SP = 0xFBuy }
    StepOver.shouldStop 0x0003us 0xFDuy cpu |> should be False

[<Fact>]
let ``shouldStop は return PC に到達しスタックが entry 深さに戻ったとき true`` () =
    let cpu = { init with PC = 0x0003us; SP = 0xFDuy }
    StepOver.shouldStop 0x0003us 0xFDuy cpu |> should be True

[<Fact>]
let ``shouldStop はスタックが戻っても PC が return target にないとき false`` () =
    let cpu = { init with PC = 0x0010us; SP = 0xFDuy }
    StepOver.shouldStop 0x0003us 0xFDuy cpu |> should be False

[<Fact>]
let ``run はネストした JSR をステップオーバーし外側 JSR の次の命令に着地する`` () =
    let h = TestHarness.create init
    // $0000: JSR $0010 ; $0003: NOP
    TestHarness.writeProgram h 0x0000us [| 0x20uy; 0x10uy; 0x00uy; 0xEAuy |]
    // $0010: JSR $0020 ; $0013: RTS
    TestHarness.writeProgram h 0x0010us [| 0x20uy; 0x20uy; 0x00uy; 0x60uy |]
    // $0020: RTS
    TestHarness.writeProgram h 0x0020us [| 0x60uy |]

    let peek = TestHarness.readMem h
    let step () = TestHarness.stepHarness h

    match StepOver.run peek step h.Ctx.Cpu 1000 with
    | Ok(StepOver.Completed cpu) -> cpu.PC |> should equal 0x0003us
    | other -> failwithf "expected Completed, got %A" other

[<Fact>]
let ``run は現在の命令が JSR でないときシングルステップする`` () =
    let h = TestHarness.create init
    TestHarness.writeProgram h 0x0000us [| 0xEAuy; 0xEAuy |] // NOP, NOP

    let peek = TestHarness.readMem h
    let step () = TestHarness.stepHarness h

    match StepOver.run peek step h.Ctx.Cpu 1000 with
    | Ok(StepOver.Completed cpu) -> cpu.PC |> should equal 0x0001us // 1 命令だけ進む
    | other -> failwithf "expected Completed, got %A" other

[<Fact>]
let ``run はサブルーチンが maxSteps 内に戻らないとき Exhausted を返す`` () =
    let h = TestHarness.create init
    // $0000: JSR $0010 ; $0010: JMP $0010
    TestHarness.writeProgram h 0x0000us [| 0x20uy; 0x10uy; 0x00uy |]
    TestHarness.writeProgram h 0x0010us [| 0x4Cuy; 0x10uy; 0x00uy |] // JMP $0010

    let peek = TestHarness.readMem h
    let step () = TestHarness.stepHarness h

    match StepOver.run peek step h.Ctx.Cpu 50 with
    | Ok(StepOver.Exhausted _) -> () // 上限到達で打ち切り
    | other -> failwithf "expected Exhausted, got %A" other
