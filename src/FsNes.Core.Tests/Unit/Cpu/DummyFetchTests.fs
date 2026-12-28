module FsNes.Core.Tests.Unit.Cpu.DummyFetchTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cpu
open FsNes.Core.Tests.Support.TestBusState

// PPU のバスに残した値が opcode になるので、$2006 から動かすと空読みが $2007 に当たり、VRAM の番地が 1 進む

let private at (pc: uint16) (sp: byte) : TestHarness =
    let cpu = CpuState.create ()
    cpu.PC <- pc
    cpu.SP <- sp
    TestHarness.create cpu

let private latch (h: TestHarness) (value: byte) =
    Bus.write h.Ctx.Bus 0x2002us value |> ignore

let private step (h: TestHarness) =
    match TestHarness.stepHarness h with
    | Ok cpu -> cpu
    | Error e -> failwith $"{e}"

let private vram (h: TestHarness) = int h.Ctx.Bus.Ppu.V

let private record (line: string -> string) (h: TestHarness) : string list =
    let log = ResizeArray<string>()

    h.Ctx.Bus.Tap.Set(
        Array.create 65536 3uy,
        fun kind addr _ _ ->
            log.Add(
                line (
                    (match kind with
                     | Read -> "R"
                     | Write -> "W")
                    + addr.ToString "X4"
                )
            )
    )

    step h |> ignore
    List.ofSeq log

let private traced (h: TestHarness) : string list = record id h

// 読みはサイクルを進めたあと、書き込みは進める前に Tap へ出る
let private timed (h: TestHarness) : string list =
    let sync = h.Ctx.Bus.Sync
    let start = sync.BusAccessCount

    record
        (fun access ->
            let cycle = sync.BusAccessCount - start + (if access.[0] = 'W' then 1 else 0)
            $"{cycle} {access}")
        h

let private oneByteOpcodes =
    [ 0x0Auy
      0x18uy
      0x4Auy
      0x58uy
      0x88uy
      0x8Auy
      0x98uy
      0x9Auy
      0xC8uy
      0xCAuy
      0xD8uy
      0x2Auy
      0x38uy
      0x6Auy
      0x78uy
      0xA8uy
      0xAAuy
      0xB8uy
      0xBAuy
      0xE8uy
      0xF8uy
      0xEAuy
      0x08uy
      0x48uy
      0x28uy
      0x68uy
      0x40uy
      0x60uy ]

[<Fact>]
let ``1 バイトの命令は、2 サイクル目に次の番地を空読みする`` () =
    let missed =
        oneByteOpcodes
        |> List.filter (fun opcode ->
            let h = at 0x2006us 0x80uy
            latch h opcode
            step h |> ignore
            vram h <> 1)

    Assert.True(missed.IsEmpty, $"空読みしなかった opcode: {missed}")

[<Fact>]
let ``飛ぶ分岐は、3 サイクル目に次の命令の番地を空読みする`` () =
    let h = at 0x2005us 0x80uy
    latch h 0x10uy
    let cpu = step h
    Assert.Equal(0x2017us, cpu.PC)
    Assert.Equal(1, vram h)

[<Fact>]
let ``飛ばない分岐は空読みしない`` () =
    let h = at 0x2005us 0x80uy
    latch h 0x30uy
    let cpu = step h
    Assert.Equal(0x2007us, cpu.PC)
    Assert.Equal(0, vram h)

[<Fact>]
let ``ページをまたぐ分岐は、4 サイクル目に上位を直す前の番地を空読みする`` () =
    let h = at 0x20FDus 0x80uy
    latch h 0x10uy
    Assert.Equal<string list>([ "R20FD"; "R20FE"; "R20FF"; "R200F" ], traced h)
    Assert.Equal(0x210Fus, h.Ctx.Cpu.PC)

[<Fact>]
let ``I/O の手前の番地の命令も、空読みが I/O に入れば読む`` () =
    let implied = at 0x1FFFus 0x80uy
    TestHarness.writeMem implied 0x1FFFus 0xE8uy
    Assert.Equal<string list>([ "R1FFF"; "R2000" ], traced implied)

    let branch = at 0x1FFEus 0x80uy
    TestHarness.writeProgram branch 0x1FFEus [| 0x10uy; 0x07uy |]
    Assert.Equal<string list>([ "R1FFE"; "R1FFF"; "R2000" ], traced branch)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``JSR は、戻り先を積んでから上位のバイトを読む`` (tapped: bool) =
    let h = at 0x0160us 0x62uy
    TestHarness.writeProgram h 0x0160us [| 0x20uy; 0x50uy; 0x06uy |]

    if tapped then
        Assert.Equal<string list>([ "R0160"; "R0161"; "W0162"; "W0161"; "R0162" ], traced h)
    else
        step h |> ignore

    Assert.Equal(0x0150us, h.Ctx.Cpu.PC)
    Assert.Equal(0x60uy, h.Ctx.Cpu.SP)
    Assert.Equal(6.0, h.Ctx.Cpu.Cycles - (CpuState.create ()).Cycles)

[<Fact>]
let ``I/O の中の JSR は、上位のバイトを 6 サイクル目に読む`` () =
    let h = at 0x2005us 0x80uy
    latch h 0x20uy
    Assert.Equal<string list>([ "1 R2005"; "2 R2006"; "4 W0180"; "5 W017F"; "6 R2007" ], timed h)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``RTS の戻り先が I/O なら、6 サイクル目に足す前の番地を空読みする`` (tapped: bool) =
    let h = at 0x0300us 0x80uy
    TestHarness.writeMem h 0x0300us 0x60uy
    TestHarness.writeProgram h 0x0181us [| 0x07uy; 0x20uy |]

    if tapped then
        Assert.Equal<string list>([ "1 R0300"; "4 R0181"; "5 R0182"; "6 R2007" ], timed h)
    else
        step h |> ignore

    Assert.Equal(0x2008us, h.Ctx.Cpu.PC)
    Assert.Equal(1, vram h)

[<Fact>]
let ``I/O の中の RTS も、戻り先の空読みは 6 サイクル目`` () =
    let h = at 0x2006us 0x80uy
    latch h 0x60uy
    TestHarness.writeProgram h 0x0181us [| 0x07uy; 0x20uy |]
    Assert.Equal<string list>([ "1 R2006"; "2 R2007"; "4 R0181"; "5 R0182"; "6 R2007" ], timed h)
    Assert.Equal(2, vram h)

[<Fact>]
let ``(d,X) は足す前のゼロページを空読みし、6 サイクル目に中身を読む`` () =
    let h = at 0x0300us 0x80uy
    h.Ctx.Cpu.X <- 4uy
    TestHarness.writeProgram h 0x0300us [| 0xA1uy; 0x10uy |]
    TestHarness.writeProgram h 0x0014us [| 0x07uy; 0x20uy |]
    Assert.Equal<string list>([ "R0300"; "R0301"; "R0010"; "R0014"; "R0015"; "R2007" ], traced h)
    Assert.Equal(6.0, h.Ctx.Cpu.Cycles - (CpuState.create ()).Cycles)

[<Fact>]
let ``I/O の中の BRK は、詰め物のバイトを 1 回だけ読む`` () =
    let h = at 0x2006us 0x80uy
    latch h 0x00uy
    Assert.Equal<string list>([ "R2006"; "R2007"; "W0180"; "W017F"; "W017E"; "RFFFE"; "RFFFF" ], traced h)

[<Fact>]
let ``ふつうの番地の命令は、空読みのぶんを読まない`` () =
    let h = at 0x0300us 0x80uy
    TestHarness.writeMem h 0x0300us 0xE8uy
    Assert.Equal<string list>([ "R0300" ], traced h)

[<Theory>]
[<InlineData(0x1FFF, false)>]
[<InlineData(0x2000, true)>]
[<InlineData(0x5FFF, true)>]
[<InlineData(0x6000, false)>]
let ``空読みで読むのは $2000 から $5FFF まで`` (back: int, reads: bool) =
    let h = at 0x0300us 0x80uy
    TestHarness.writeMem h 0x0300us 0x60uy
    TestHarness.writeProgram h 0x0181us [| byte back; byte (back >>> 8) |]
    Assert.Equal(reads, List.contains ("R" + back.ToString "X4") (traced h))

[<Theory>]
[<InlineData(0x1FFE, 0x87)>]
[<InlineData(0x1FFF, 0x86)>]
let ``速い道でも、I/O の手前の分岐は空読みする`` (pc: int, offset: int) =
    let h = at (uint16 pc) 0x80uy
    TestHarness.writeProgram h 0x1FFEus [| 0x10uy; 0x10uy |]

    if pc = 0x1FFE then
        TestHarness.writeMem h 0x1FFFus (byte offset)
    else
        latch h (byte offset)

    let cpu = step h
    Assert.Equal(0x1F87us, cpu.PC)
    Assert.Equal(1, vram h)

[<Fact>]
let ``$4015 から動かした ASL A は、$4016 を空読みしてコントローラーを 1 つ進める`` () =
    let h = at 0x4015us 0x80uy
    let bus = h.Ctx.Bus

    for address, value in [ 0x4015us, 0x0Auy; 0x4007us, 0x08uy; 0x400Fus, 0x08uy ] do
        Bus.write bus address value |> ignore

    Bus.setInput bus 0 0x01uy
    Bus.write bus 0x4016us 1uy |> ignore
    Bus.write bus 0x4016us 0uy |> ignore
    step h |> ignore
    Assert.Equal(0x0Auy, h.Ctx.LastOpcode)
    Assert.Equal(0uy, Bus.readValue bus 0x4016us &&& 1uy)

// $2000 と $2001 はバスに残した $10 を返すので、BPL +$10 になる。最後のサイクルが空読みそのものになるので、命令の終わりには進めるサイクルが残らない
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``I/O の中で飛ぶ分岐も、最後のサイクルの前の割り込みの線を残す`` (line: bool) =
    let h = at 0x2000us 0xFDuy
    latch h 0x10uy
    let sync = h.Ctx.Bus.Sync
    sync.WantNmi <- line
    sync.LastNmi <- line
    sync.FreshNmi <- line
    let cpu = step h
    Assert.Equal(0x2012us, cpu.PC)
    Assert.Equal(line, sync.LastNmi)
    Assert.Equal(not line, sync.FreshNmi)

let private stackProgram (opcode: byte) : TestHarness =
    let h = at 0x0300us 0x80uy
    h.Ctx.Cpu.X <- 4uy
    h.Ctx.Cpu.Y <- 4uy
    TestHarness.writeProgram h 0x0300us [| opcode; 0x10uy; 0x04uy |]
    h

// 読んでも値を捨てるサイクルは Tap に出ないので、残りの読み書きが何サイクル目かで見る
[<Theory>]
[<InlineData(0x20uy, "1 R0300,2 R0301,4 W0180,5 W017F,6 R0302")>]
[<InlineData(0x60uy, "1 R0300,4 R0181,5 R0182")>]
[<InlineData(0x40uy, "1 R0300,4 R0181,5 R0182,6 R0183")>]
[<InlineData(0x48uy, "1 R0300,3 W0180")>]
[<InlineData(0x08uy, "1 R0300,3 W0180")>]
[<InlineData(0x68uy, "1 R0300,4 R0181")>]
[<InlineData(0x28uy, "1 R0300,4 R0181")>]
[<InlineData(0xB5uy, "1 R0300,2 R0301,4 R0014")>]
[<InlineData(0xB6uy, "1 R0300,2 R0301,4 R0014")>]
[<InlineData(0x95uy, "1 R0300,2 R0301,4 W0014")>]
let ``捨てるサイクルは、命令の終わりでなく本来の位置で進める`` (opcode: byte, expected: string) =
    Assert.Equal(expected, stackProgram opcode |> timed |> String.concat ",")

[<Theory>]
[<InlineData(0x20uy, 6)>]
[<InlineData(0x60uy, 5)>]
[<InlineData(0x48uy, 3)>]
[<InlineData(0x68uy, 4)>]
[<InlineData(0xB5uy, 4)>]
let ``速い道でも、捨てるサイクルを命令の途中で進める`` (opcode: byte, cycles: int) =
    let h = stackProgram opcode
    step h |> ignore
    Assert.Equal(cycles, h.Ctx.Bus.Sync.BusAccessCount)

// $4013 と $4014 はバスに残した $90 を返すので BCC $3FA5 になる。3 サイクル目の $4015 の空読みで旗が下りても、
// その前に見た割り込みの線で決まる
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``ページをまたぐ分岐の空読みがフレームの割り込みの旗を下ろしても、割り込みには入る`` (line: bool) =
    let h = at 0x4013us 0x80uy
    let bus = h.Ctx.Bus
    h.Ctx.Cpu.P <- h.Ctx.Cpu.P &&& ~~~StatusFlags.C
    bus.DataBus <- 0x90uy
    bus.Apu.FrameIrq <- line
    let cpu = step h
    Assert.Equal(0x3FA5us, cpu.PC)
    Assert.Equal(line, Bus.irqPolled bus)
    Bus.read bus 0x0000us |> ignore
    Assert.False bus.Apu.FrameIrq
