module FsNes.Core.Tests.Unit.Cpu.AddressingTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

let private mkCtx () = TestHarness.create CpuState.initial

let private resolve (h: TestHarness) operandPc mode = Addressing.resolve h.Ctx operandPc mode

let private assertResolution (expected: AddressResolution) (r: AddressResolution) =
    r.Address |> should equal expected.Address
    r.ExtraCycles |> should equal expected.ExtraCycles

[<Fact>]
let ``Implied は追加サイクルなしでアドレス 0 を返す`` () =
    resolve (mkCtx ()) 0x0200us Implied
    |> assertResolution { Address = 0us; ExtraCycles = 0 }

[<Fact>]
let ``Accumulator は追加サイクルなしでアドレス 0 を返す`` () =
    resolve (mkCtx ()) 0x0200us Accumulator
    |> assertResolution { Address = 0us; ExtraCycles = 0 }

[<Fact>]
let ``Immediate は operandPc をアドレスとして返す`` () =
    resolve (mkCtx ()) 0x0201us Immediate
    |> assertResolution { Address = 0x0201us; ExtraCycles = 0 }

[<Fact>]
let ``ZeroPage は 1 バイト読みゼロページアドレスとして使う`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x42uy

    resolve h 0x0200us ZeroPage
    |> assertResolution { Address = 0x0042us; ExtraCycles = 0 }

[<Fact>]
let ``ZeroPageX はオーバーフロー時にゼロページ内でラップする`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xF0uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with X = 0x20uy } }

    resolve h 0x0200us ZeroPageX
    |> assertResolution { Address = 0x0010us; ExtraCycles = 0 }

[<Fact>]
let ``ZeroPageY はオーバーフロー時にゼロページ内でラップする`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xF0uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with Y = 0x20uy } }

    resolve h 0x0200us ZeroPageY
    |> assertResolution { Address = 0x0010us; ExtraCycles = 0 }

[<Fact>]
let ``Absolute はリトルエンディアンの 16-bit アドレスを読む`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x34uy
    TestHarness.writeMem h 0x0201us 0x12uy

    resolve h 0x0200us Absolute
    |> assertResolution { Address = 0x1234us; ExtraCycles = 0 }

[<Fact>]
let ``AbsoluteX は page cross 時に追加サイクルを加える`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xFFuy
    TestHarness.writeMem h 0x0201us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with X = 0x01uy } }

    resolve h 0x0200us AbsoluteX
    |> assertResolution { Address = 0x1100us; ExtraCycles = 1 }

[<Fact>]
let ``AbsoluteX は同一ページのとき追加サイクルなし`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x10uy
    TestHarness.writeMem h 0x0201us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with X = 0x01uy } }

    resolve h 0x0200us AbsoluteX
    |> assertResolution { Address = 0x1011us; ExtraCycles = 0 }

[<Fact>]
let ``AbsoluteY は同一ページのとき追加サイクルなし`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x10uy
    TestHarness.writeMem h 0x0201us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with Y = 0x01uy } }

    resolve h 0x0200us AbsoluteY
    |> assertResolution { Address = 0x1011us; ExtraCycles = 0 }

[<Fact>]
let ``AbsoluteY は page cross 時に追加サイクルを加える`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xFFuy
    TestHarness.writeMem h 0x0201us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with Y = 0x01uy } }

    resolve h 0x0200us AbsoluteY
    |> assertResolution { Address = 0x1100us; ExtraCycles = 1 }

[<Fact>]
let ``Indirect は $xxFF で NES のページ境界バグを持つ`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xFFuy
    TestHarness.writeMem h 0x0201us 0x10uy
    TestHarness.writeMem h 0x10FFus 0x34uy
    TestHarness.writeMem h 0x1000us 0x12uy
    TestHarness.writeMem h 0x1100us 0xFFuy

    resolve h 0x0200us Indirect
    |> assertResolution { Address = 0x1234us; ExtraCycles = 0 }

[<Fact>]
let ``IndirectX は pre-indexed indirect アドレスを解決する`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with X = 0x04uy } }

    TestHarness.writeMem h 0x0014us 0x00uy
    TestHarness.writeMem h 0x0015us 0x03uy

    resolve h 0x0200us IndirectX
    |> assertResolution { Address = 0x0300us; ExtraCycles = 0 }

[<Fact>]
let ``IndirectY は page cross ありで post-indexed indirect を解決する`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x10uy
    TestHarness.writeMem h 0x0010us 0xFFuy
    TestHarness.writeMem h 0x0011us 0x10uy

    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with Y = 0x01uy } }

    resolve h 0x0200us IndirectY
    |> assertResolution { Address = 0x1100us; ExtraCycles = 1 }

[<Fact>]
let ``Relative は正の符号付きオフセットを解決する`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0x10uy

    resolve h 0x0200us Relative
    |> assertResolution { Address = 0x0211us; ExtraCycles = 0 }

[<Fact>]
let ``Relative は負の符号付きオフセットを解決する`` () =
    let h = mkCtx ()
    TestHarness.writeMem h 0x0200us 0xF0uy

    resolve h 0x0200us Relative
    |> assertResolution { Address = 0x01F1us; ExtraCycles = 0 }
