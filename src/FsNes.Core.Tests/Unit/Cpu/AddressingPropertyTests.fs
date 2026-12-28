module FsNes.Core.Tests.Unit.Cpu.AddressingPropertyTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// 代表の値は AddressingTests で見る。ここは折り返し・ページまたぎ・符号つきの分岐を、入力の全域か境目の代表で見る

let private mk () = TestHarness.create CpuState.initial

let private withX (h: TestHarness) (x: byte) =
    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with X = x } }

let private withY (h: TestHarness) (y: byte) =
    h.Ctx <-
        { h.Ctx with
            Cpu = { h.Ctx.Cpu with Y = y } }

let private resolved (h: TestHarness) operandPc mode : AddressResolution = Addressing.resolve h.Ctx operandPc mode

// 境目をまたぐ代表のオフセット
let private idxSamples = [ 0uy; 1uy; 0x7Fuy; 0x80uy; 0xFEuy; 0xFFuy ]

[<Fact>]
let ``property ZeroPageX: 全 b × 代表 X で (b+X) mod 256・zero page を出ない`` () =
    for b in 0..255 do
        for x in idxSamples do
            let h = mk ()
            TestHarness.writeMem h 0x0200us (byte b)
            withX h x
            let r = resolved h 0x0200us ZeroPageX
            let expected = uint16 ((b + int x) &&& 0xFF)
            Assert.True((r.Address = expected), $"b={b} X={x}: got {r.Address} want {expected}")
            Assert.True((r.Address < 0x0100us), $"b={b} X={x}: zero page を出た {r.Address}")
            r.ExtraCycles |> should equal 0

[<Fact>]
let ``property ZeroPageY: 全 b × 代表 Y で (b+Y) mod 256`` () =
    for b in 0..255 do
        for y in idxSamples do
            let h = mk ()
            TestHarness.writeMem h 0x0200us (byte b)
            withY h y
            let r = resolved h 0x0200us ZeroPageY
            Assert.True((r.Address = uint16 ((b + int y) &&& 0xFF)), $"b={b} Y={y}: got {r.Address}")

let private absBaseSamples =
    [ 0x2000us
      0x20F0us
      0x20FFus
      0x20F1us
      0x00FFus
      0xFFFFus
      0x8000us
      0x80FFus ]

let private writeWord (h: TestHarness) (at: uint16) (w: uint16) =
    TestHarness.writeMem h at (byte w)
    TestHarness.writeMem h (at + 1us) (byte (w >>> 8))

[<Fact>]
let ``property AbsoluteX: addr と page-cross ExtraCycles が全境界で正しい`` () =
    for baseAddr in absBaseSamples do
        for x in idxSamples do
            let h = mk ()
            writeWord h 0x0200us baseAddr
            withX h x
            let r = resolved h 0x0200us AbsoluteX
            let addr = baseAddr + uint16 x

            let cross =
                if (baseAddr &&& 0xFF00us) <> (addr &&& 0xFF00us) then
                    1
                else
                    0

            Assert.True((r.Address = addr), $"base={baseAddr} X={x}: got {r.Address} want {addr}")
            Assert.True((r.ExtraCycles = cross), $"base={baseAddr} X={x}: cross got {r.ExtraCycles} want {cross}")

[<Fact>]
let ``property AbsoluteY: addr と page-cross ExtraCycles が全境界で正しい`` () =
    for baseAddr in absBaseSamples do
        for y in idxSamples do
            let h = mk ()
            writeWord h 0x0200us baseAddr
            withY h y
            let r = resolved h 0x0200us AbsoluteY
            let addr = baseAddr + uint16 y

            let cross =
                if (baseAddr &&& 0xFF00us) <> (addr &&& 0xFF00us) then
                    1
                else
                    0

            Assert.True((r.Address = addr), $"base={baseAddr} Y={y}: got {r.Address} want {addr}")
            Assert.True((r.ExtraCycles = cross), $"base={baseAddr} Y={y}: cross got {r.ExtraCycles}")

[<Fact>]
let ``property AbsoluteX: 0xFFFF+1 は 0x0000 へ wrap しページ跨ぎ`` () =
    let h = mk ()
    writeWord h 0x0200us 0xFFFFus
    withX h 0x01uy
    let r = resolved h 0x0200us AbsoluteX
    r.Address |> should equal 0x0000us
    r.ExtraCycles |> should equal 1

[<Fact>]
let ``property Indirect: 下位=0xFF のとき hi はページ内へ wrap して読む（6502 バグ）`` () =
    // ptr=page*0x100+0xFF のとき hi は (page*0x100) から読む（ptr+1=次ページ先頭ではない）。
    for page in [ 0x02; 0x03; 0x10; 0x1F ] do
        let h = mk ()
        let ptr = uint16 (page * 0x100 + 0xFF)
        writeWord h 0x0400us ptr // operand → ptr
        TestHarness.writeMem h ptr 0x34uy // lo は ptr から
        TestHarness.writeMem h (uint16 (page * 0x100)) 0x12uy // hi はページ先頭へ wrap
        // バグが無ければ読む次のページの先頭は 0 のままなので、結果で見分けられる
        let r = resolved h 0x0400us Indirect
        Assert.True((r.Address = 0x1234us), $"page={page}: got {r.Address}（$xxFF バグ未再現なら別値）")

[<Fact>]
let ``property Indirect: 下位≠0xFF は通常どおり ptr+1 から hi を読む`` () =
    let h = mk ()
    writeWord h 0x0400us 0x02F0us // ptr=0x02F0（下位≠0xFF）
    TestHarness.writeMem h 0x02F0us 0x34uy
    TestHarness.writeMem h 0x02F1us 0x12uy
    let r = resolved h 0x0400us Indirect
    r.Address |> should equal 0x1234us

[<Fact>]
let ``property IndirectX: (b+X) と (zp+1) が zero page 内で wrap`` () =
    // b+X が 0xFF に達すると hi ポインタは (0xFF+1)&0xFF=0x00 から読む。
    let h = mk ()
    TestHarness.writeMem h 0x0200us 0xFEuy // b
    withX h 0x01uy // b+X = 0xFF
    TestHarness.writeMem h 0x00FFus 0x34uy // lo は zp 0xFF
    TestHarness.writeMem h 0x0000us 0x12uy // hi は zp 0x00 へ wrap
    let r = resolved h 0x0200us IndirectX
    r.Address |> should equal 0x1234us

[<Fact>]
let ``property IndirectY: addr=(base+Y) と page-cross ExtraCycles が全境界で正しい`` () =
    for baseAddr in absBaseSamples do
        for y in idxSamples do
            let h = mk ()
            TestHarness.writeMem h 0x0200us 0x40uy // zp ポインタ位置 = 0x40
            TestHarness.writeMem h 0x0040us (byte baseAddr) // base lo
            TestHarness.writeMem h 0x0041us (byte (baseAddr >>> 8)) // base hi
            withY h y
            let r = resolved h 0x0200us IndirectY
            let addr = baseAddr + uint16 y

            let cross =
                if (baseAddr &&& 0xFF00us) <> (addr &&& 0xFF00us) then
                    1
                else
                    0

            Assert.True((r.Address = addr), $"base={baseAddr} Y={y}: got {r.Address} want {addr}")
            Assert.True((r.ExtraCycles = cross), $"base={baseAddr} Y={y}: cross got {r.ExtraCycles}")

[<Fact>]
let ``property IndirectY: zp=0xFF のとき base hi は zp 0x00 へ wrap`` () =
    let h = mk ()
    TestHarness.writeMem h 0x0200us 0xFFuy // zp ポインタ位置 = 0xFF
    TestHarness.writeMem h 0x00FFus 0x34uy // base lo は zp 0xFF
    TestHarness.writeMem h 0x0000us 0x12uy // base hi は zp 0x00 へ wrap
    withY h 0x00uy
    let r = resolved h 0x0200us IndirectY
    r.Address |> should equal 0x1234us

[<Fact>]
let ``property Relative: 全 offset で (operandPc+1) + signed(offset)`` () =
    let operandPc = 0x0210us

    for off in 0..255 do
        let h = mk ()
        TestHarness.writeMem h operandPc (byte off)
        let r = resolved h operandPc Relative
        let signed = int (sbyte (byte off))
        let expected = uint16 ((int operandPc + 1 + signed) &&& 0xFFFF)
        Assert.True((r.Address = expected), $"off={off}(signed {signed}): got {r.Address} want {expected}")
