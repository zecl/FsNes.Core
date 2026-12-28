module FsNes.Core.Tests.Unit.Bus.MapperIrqPollBusTests

open Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private newBus (mapper: int) (deferred: bool) : BusState =
    let cart =
        { Header =
            { Mapper = mapper
              PrgBanks = 16
              ChrBanks = 32
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (16 * 0x4000)
          ChrRom = Array.zeroCreate<byte> (256 * 0x400)
          PrgRam = Array.zeroCreate<byte> 8192 }

    let m = Mapper.create cart |> Option.get

    let bus =
        Bus.create cart m (PpuState.create ()) (PpuBus(cart.ChrRom, cart.Header.Mirror))

    bus.PpuDeferred <- bus.PpuDeferred && deferred
    bus.ApuDeferred <- bus.ApuDeferred && deferred
    Bus.write bus 0x4017us 0x40uy |> ignore
    bus

type private Access =
    | W of int * int
    | R of int

let private apply (bus: BusState) (access: Access) : unit =
    match access with
    | W(a, v) -> Bus.write bus (uint16 a) (byte v) |> ignore
    | R a -> Bus.read bus (uint16 a) |> ignore

let private pass (bus: BusState) (cycles: int) : unit =
    if cycles = 1 then
        Bus.read bus 0x0000us |> ignore
    else
        Bus.beginCpuStep bus 0us false |> ignore
        Bus.endCpuStep bus cycles |> ignore

let private regs (mapper: int) : Access list * Access list * int =
    let vrc4 (index: int) =
        let v = Vrc.variantFor 21
        let a0 = if index &&& 1 <> 0 then 1 <<< v.A0Bits.[0] else 0
        let a1 = if index &&& 2 <> 0 then 1 <<< v.A1Bits.[0] else 0
        0xF000 ||| a0 ||| a1

    match mapper with
    | 21 -> [ W(vrc4 0, 0x00); W(vrc4 1, 0x0F); W(vrc4 2, 0x07) ], [ W(vrc4 3, 0) ], 2000
    | 73 -> [ W(0x8000, 0); W(0x9000, 0); W(0xA000, 0x0F); W(0xB000, 0x0F); W(0xC000, 3) ], [ W(0xD000, 0) ], 2000
    | 16 -> [ W(0x800B, 0); W(0x800C, 2); W(0x800A, 1) ], [ W(0x800B, 0x40); W(0x800C, 0); W(0x800A, 1) ], 2000
    | 18 ->
        [ W(0xE000, 0)
          W(0xE001, 0)
          W(0xE002, 2)
          W(0xE003, 0)
          W(0xF000, 0)
          W(0xF001, 1) ],
        [ W(0xF000, 0); W(0xF001, 1) ],
        3000
    | 65 -> [ W(0x9005, 2); W(0x9006, 0); W(0x9004, 0); W(0x9003, 0x80) ], [ W(0x9004, 0); W(0x9003, 0x80) ], 3000
    | 67 ->
        [ W(0xC800, 2); W(0xC800, 0); W(0xD800, 0x10) ],
        [ W(0x8000, 0); W(0xD800, 0); W(0xC800, 2); W(0xC800, 0); W(0xD800, 0x10) ],
        3000
    | 24 -> [ W(0xF000, 0xC0); W(0xF001, 0x07) ], [ W(0xF002, 0) ], 2000
    | 85 -> [ W(0xE010, 0xC0); W(0xF000, 0x07) ], [ W(0xF010, 0) ], 2000
    | 19 -> [ W(0x5000, 0x80); W(0x5800, 0xFF) ], [ W(0x5000, 0x80); W(0x5800, 0xFF) ], 2000
    | 69 ->
        let start =
            [ W(0x8000, 0x0E)
              W(0xA000, 0x80)
              W(0x8000, 0x0F)
              W(0xA000, 0)
              W(0x8000, 0x0D)
              W(0xA000, 0x81) ]

        start, start, 2000
    | 5 -> [ W(0x2001, 0x1E); W(0x5203, 20); W(0x5204, 0x80) ], [ R 0x5204 ], 100000
    | 4 ->
        [ W(0x2000, 0x08); W(0x2001, 0x1E); W(0xC000, 7); W(0xC001, 0); W(0xE001, 0) ],
        [ W(0xE000, 0); W(0xE001, 0) ],
        100000
    | 48 ->
        [ W(0x2000, 0x08)
          W(0x2001, 0x1E)
          W(0xC000, 0xF8)
          W(0xC001, 0)
          W(0xC002, 0) ],
        [ W(0xC003, 0); W(0xC002, 0) ],
        100000
    | m -> failwith $"表に無いマッパー {m}"

let mappers: TheoryData<int> =
    TheoryData<int>([| 21; 73; 16; 18; 65; 67; 24; 85; 19; 69; 5; 48; 4 |])

[<Theory>]
[<MemberData(nameof mappers)>]
let ``CPU から見える IRQ の線は、1 サイクル前の終わりの線と同じ`` (mapper: int) =
    let bus = newBus mapper false
    let setup, ack, total = regs mapper
    let mutable before = Bus.irqVisible bus
    let mutable rises = 0
    let mutable falls = 0
    let mutable n = 0

    let one (access: Access) =
        apply bus access
        n <- n + 1
        let now = Bus.irqVisible bus
        Assert.Equal($"mapper {mapper} {n} {before}", $"mapper {mapper} {n} {Bus.irqPolled bus}")

        if now && not before then
            rises <- rises + 1
        elif before && not now then
            falls <- falls + 1

        before <- now

    List.iter one setup

    while n < total do
        one (R 0)

        if before then
            for _ in 1 .. rises % 5 do
                one (R 0)

            List.iter one ack

    Assert.True(rises >= 2 && falls >= 2, $"mapper {mapper}: 線が {rises} 回立ち、{falls} 回下りた")

[<Theory>]
[<MemberData(nameof mappers)>]
let ``CPU から見える IRQ の線は、サイクルをまとめて進めても毎サイクルの道と同じ`` (mapper: int) =
    let slow = newBus mapper false
    let fast = newBus mapper true
    let setup, ack, total = regs mapper

    let both (access: Access) =
        apply slow access
        apply fast access

    let same (n: int) =
        Assert.Equal($"mapper {mapper} {n} {Bus.irqPolled slow}", $"mapper {mapper} {n} {Bus.irqPolled fast}")

    List.iter both setup
    let sizes = [| 1; 2; 3; 1; 4; 7; 1; 5 |]
    let mutable n = 0
    let mutable i = 0
    let mutable rises = 0
    let mutable held = false

    while n < total do
        let k = sizes.[i % sizes.Length]

        for _ in 1..k do
            pass slow 1

        pass fast k
        n <- n + k
        i <- i + 1
        same n
        let seen = Bus.irqPolled slow

        if seen && not held then
            rises <- rises + 1

        held <- seen

        if seen && i % 3 = 0 then
            for access in ack do
                both access
                same n

    Assert.True(rises >= 2, $"mapper {mapper}: 線が {rises} 回しか立っていない")

[<Theory>]
[<InlineData(24, false)>]
[<InlineData(24, true)>]
[<InlineData(4, false)>]
[<InlineData(4, true)>]
let ``OAM DMA の間に立った線は、DMA を始めた命令では見えず、次のサイクルのあとに見える`` (mapper: int, deferred: bool) =
    let bus = newBus mapper deferred

    let setup =
        match mapper with
        | 4 -> [ W(0x2000, 0x08); W(0x2001, 0x1E); W(0xC000, 1); W(0xC001, 0); W(0xE001, 0) ]
        | m -> (let setup, _, _ = regs m in setup)

    List.iter (apply bus) setup
    Assert.False(Bus.irqVisible bus)
    apply bus (W(0x4014, 0))
    Assert.True(Bus.irqVisible bus)
    Assert.False(Bus.irqPolled bus)
    pass bus 1
    Assert.True(Bus.irqPolled bus)

let private a12ByCpu: Access list =
    [ W(0xC000, 0)
      W(0xC001, 0)
      W(0xE001, 0)
      W(0x2006, 0x0F)
      W(0x2006, 0xFF)
      R 0
      R 0
      R 0 ]

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``MMC3: $2006 と $2007 で立った線と $E000 で下りた線は、次のサイクルのあとに見える`` (deferred: bool) =
    let raisedBy (raise: Access list) =
        let bus = newBus 4 deferred
        List.iter (apply bus) a12ByCpu

        for access in raise do
            Assert.False bus.Irq.Pending
            apply bus access

        Assert.True bus.Irq.Pending
        Assert.False(Bus.irqPolled bus)
        bus

    for raise in [ [ W(0x2006, 0x10); W(0x2006, 0x00) ]; [ R 0x2007 ]; [ W(0x2007, 0) ] ] do
        let bus = raisedBy raise
        pass bus 1
        Assert.True(Bus.irqPolled bus)
        pass bus 5
        Assert.True(Bus.irqPolled bus)
        apply bus (W(0xE000, 0))
        Assert.False bus.Irq.Pending
        Assert.True(Bus.irqPolled bus)
        pass bus 1
        Assert.False(Bus.irqPolled bus)

let private Origin = 0xE000
let private Handler = 0xF000

let private sta (value: int) (address: int) =
    [ 0xA9uy; byte value; 0x8Duy; byte address; byte (address >>> 8) ]

let private image (flags6: int) (flags7: int) (program: byte list) : byte[] =
    let bank = Array.create 0x2000 0xEAuy

    let put (at: int) (bytes: byte list) =
        bytes |> List.iteri (fun i b -> bank.[at - Origin + i] <- b)

    put Origin program

    put
        Handler
        [ 0xBAuy
          0xBDuy
          0x02uy
          0x01uy
          0x85uy
          0x10uy
          0xBDuy
          0x03uy
          0x01uy
          0x85uy
          0x11uy
          0x4Cuy ]

    put (Handler + 12) [ byte (Handler + 11); byte ((Handler + 11) >>> 8) ]

    put
        0xFFFA
        [ byte Handler
          byte (Handler >>> 8)
          byte Origin
          byte (Origin >>> 8)
          byte Handler
          byte (Handler >>> 8) ]

    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 1uy; byte flags6; byte flags7 |] 0 header 0 8
    Array.concat [ header; Array.concat (Array.replicate 16 bank); Array.zeroCreate 0x2000 ]

let private boot: byte list =
    [ 0xA2uy; 0xFFuy; 0x9Auy; 0xA9uy; 0x40uy; 0x8Duy; 0x17uy; 0x40uy; 0x58uy ]

let private rom (control: int) (clocks: int) (body: byte list) (repeat: int) : byte[] * int =
    let latch = 0x100 - clocks

    let reg =
        (let setup, _, _ = regs 21 in setup)
        |> List.map (function
            | W(a, _) -> a
            | R a -> a)

    let start =
        boot
        @ sta (latch &&& 0x0F) reg.[0]
        @ sta (latch >>> 4) reg.[1]
        @ sta control reg.[2]

    image 0x50 0x10 (start @ (List.replicate repeat body |> List.concat)), Origin + start.Length

type Path =
    | Frame = 0
    | Step = 1
    | SaveAndLoad = 2

let private returnAddress (bytes: byte[]) (path: Path) : int =
    match NesEmulator.LoadRomBytes bytes with
    | Error e -> failwithf "%A" e
    | Ok emu ->
        if path = Path.Frame then
            (emu :> IEmulator).RunFrame()
        else
            for _ in 1..120 do
                if path = Path.SaveAndLoad then
                    let saver = emu :> ISaveState
                    saver.LoadState(saver.SaveState())

                match NesMachine.stepInPlace emu.Machine with
                | ValueNone -> ()
                | ValueSome e -> failwithf "%A" e

        let at =
            int (NesMachine.peek emu.Machine 0x10us)
            ||| (int (NesMachine.peek emu.Machine 0x11us) <<< 8)

        Assert.NotEqual(0, at)
        at

let private entered (clocks: int) (body: byte list) (path: Path) : int =
    let bytes, first = rom 0x06 clocks body 40
    (returnAddress bytes path - first) / body.Length

let private ceilDiv (a: int) (b: int) = (a + b - 1) / b

[<Theory>]
[<InlineData(Path.Frame)>]
[<InlineData(Path.Step)>]
[<InlineData(Path.SaveAndLoad)>]
let ``VRC4: 線が立ったサイクルのあとにもう 1 サイクルある命令のあとで IRQ に入る`` (path: Path) =
    for clocks in 8..40 do
        Assert.Equal($"{clocks}: {ceilDiv (clocks + 1) 2}", $"{clocks}: {entered clocks [ 0xEAuy ] path}")

[<Theory>]
[<InlineData(Path.Frame)>]
[<InlineData(Path.Step)>]
[<InlineData(Path.SaveAndLoad)>]
let ``VRC4: ページをまたがずに飛ぶ分岐では、線が立ったあとに 2 サイクルいる`` (path: Path) =
    for clocks in 8..40 do
        Assert.Equal($"{clocks}: {ceilDiv (clocks + 2) 3}", $"{clocks}: {entered clocks [ 0xD0uy; 0x00uy ] path}")

let private raiseByAddress: byte list =
    boot
    @ sta 0 0xC000
    @ sta 0 0xC001
    @ sta 0 0xE001
    @ sta 0x00 0x2006
    @ sta 0x00 0x2006
    @ sta 0x10 0x2006
    @ sta 0x10 0x2006

[<Theory>]
[<InlineData(Path.Frame)>]
[<InlineData(Path.Step)>]
[<InlineData(Path.SaveAndLoad)>]
let ``MMC3: $2006 の書き込みで立った IRQ には、その次の命令のあとで入る`` (path: Path) =
    let after = Origin + raiseByAddress.Length
    Assert.Equal(after + 1, returnAddress (image 0x40 0x00 raiseByAddress) path)

[<Theory>]
[<InlineData(Path.Frame)>]
[<InlineData(Path.Step)>]
[<InlineData(Path.SaveAndLoad)>]
let ``MMC3: 立った線を次の命令の $E000 で下ろしても、その命令のあとで IRQ に入る`` (path: Path) =
    let after = Origin + raiseByAddress.Length
    let program = raiseByAddress @ [ 0x8Duy; 0x00uy; 0xE0uy ]
    Assert.Equal(after + 3, returnAddress (image 0x40 0x00 program) path)

[<Fact>]
let ``VRC4: 空回りを飛ばして進めても、IRQ に入る時刻は 1 命令ずつの道と同じ`` () =
    let load (clocks: int) =
        let bytes, first = rom 0x02 clocks [ 0x4Cuy; 0uy; 0uy ] 1
        let at = 16 + (first - Origin)

        for bank in 0..15 do
            bytes.[at + bank * 0x2000 + 1] <- byte first
            bytes.[at + bank * 0x2000 + 2] <- byte (first >>> 8)
            let handler = 16 + bank * 0x2000 + (Handler - Origin)
            Array.blit [| 0xE6uy; 0x12uy; 0xD0uy; 0xFCuy; 0xE6uy; 0x13uy; 0xD0uy; 0xF8uy |] 0 bytes handler 8

        match NesEmulator.LoadRomBytes bytes with
        | Ok emu -> emu
        | Error e -> failwithf "%A" e

    let seen (emu: NesEmulator) =
        let count =
            int (NesMachine.peek emu.Machine 0x12us)
            ||| (int (NesMachine.peek emu.Machine 0x13us) <<< 8)

        Assert.NotEqual(0, count)
        $"{count} {(NesMachine.cpu emu.Machine).PC} {(NesMachine.cpu emu.Machine).Cycles}"

    for clocks in 10..3..220 do
        let frame = load clocks
        let step = load clocks
        (frame :> IEmulator).RunFrame()
        let target = NesMachine.frameCount step.Machine + 1UL

        while NesMachine.frameCount step.Machine < target do
            match NesMachine.stepInPlace step.Machine with
            | ValueNone -> ()
            | ValueSome e -> failwithf "%A" e

        Assert.Equal($"{clocks}: {seen step}", $"{clocks}: {seen frame}")
