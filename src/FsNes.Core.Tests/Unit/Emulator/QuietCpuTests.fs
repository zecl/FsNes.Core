[<Xunit.Collection("OpcodeTable")>]
module FsNes.Core.Tests.Unit.Emulator.QuietCpuTests

open System
open System.Collections.Generic
open Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Cpu
open FsNes.Core.Emulator
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support.TestBusState

// 公式命令 151 個。オペランドの字もこの中から選ぶので、途中の番地へ飛んでも公式命令として読める。
let private official: (byte * int)[] =
    [| for op in 0..255 do
           match OpcodeTable.entry op with
           | Some e when not (e.Mnemonic.StartsWith "*") -> byte op, int e.OperandSize
           | _ -> () |]

let private bytesWhere (f: byte -> bool) =
    official |> Array.map fst |> Array.filter f

let private anyByte = bytesWhere (fun _ -> true)
let private ramHigh = bytesWhere (fun b -> b < 0x08uy)
let private romHigh = bytesWhere (fun b -> b >= 0x80uy)

let private rare =
    HashSet [ 0x00uy; 0x40uy; 0x60uy; 0x6Cuy; 0x28uy; 0x58uy; 0x78uy; 0x9Auy ]

let private rom (seed: int) (mapper: int) (prg16: int) : byte[] =
    let rng = Random seed
    let pick (a: byte[]) = a.[rng.Next a.Length]
    let prg = Array.zeroCreate<byte> (prg16 * 0x4000)
    let mutable i = 0

    while i < prg.Length do
        let op, size = official.[rng.Next official.Length]

        if not (rare.Contains op) || rng.Next 6 = 0 then
            let high =
                if op = 0x4Cuy || op = 0x20uy then pick romHigh
                elif rng.Next 8 = 0 then pick anyByte
                elif rng.Next 3 = 0 then pick romHigh
                else pick ramHigh

            for k, b in List.indexed [ op; pick anyByte; high ] do
                if k <= size && i + k < prg.Length then
                    prg.[i + k] <- b

            i <- i + 1 + size

    for bank in 0x2000..0x2000 .. prg.Length do
        Array.blit [| 0x05uy; 0xE5uy; 0x01uy; 0xE1uy; 0x09uy; 0xE9uy |] 0 prg (bank - 6) 6

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           byte prg16
           4uy
           byte (mapper <<< 4)
           byte (mapper &&& 0xF0) |]

    Array.concat [ header; Array.zeroCreate 8; prg; Array.zeroCreate 0x8000 ]

let private state (m: NesMachine) = SaveState.serialize (SaveState.toDto m)

let private compareBytes (seen: int[]) (name: string) (bytes: byte[]) (idleSkip: bool) (frames: int) : int =

    let emu =
        match NesEmulator.LoadRomBytes bytes with
        | Ok e -> e
        | Error e -> failwith $"{name}: {e}"

    emu.IdleSkip <- idleSkip

    let slow =
        match NesMachine.loadRomBytes bytes with
        | Ok m -> m
        | Error e -> failwith $"{name}: {e}"

    let mutable frame = 0
    let mutable going = true

    while going && frame < frames do
        let target = NesMachine.frameCount slow + 1UL
        let mutable steps = 0
        let mutable error = false

        while not error && NesMachine.frameCount slow < target do
            let op = int (NesMachine.peek slow (NesMachine.cpu slow).PC)

            match NesMachine.stepInPlace slow with
            | ValueSome _ -> error <- true
            | ValueNone ->
                steps <- steps + 1
                seen.[op] <- seen.[op] + 1

        if error then
            Assert.ThrowsAny<exn>(fun () -> (emu :> IEmulator).RunFrame()) |> ignore
            going <- false
        else
            (emu :> IEmulator).RunFrame()
            frame <- frame + 1

            if not idleSkip then
                Assert.Equal($"{name} frame={frame} steps={steps}", $"{name} frame={frame} steps={emu.LastSteps}")

            let _, a = NesMachine.drainAudio slow
            let _, b = NesMachine.drainAudio emu.Machine
            Assert.True((a = b), $"{name}: {frame} フレーム目の音が違う")
            Assert.True((state slow = state emu.Machine), $"{name}: {frame} フレーム目の状態が違う")

            let pictures =
                (NesMachine.ppu slow).FrameBuffer.AsSpan().SequenceEqual((emu :> IEmulator).FrameBuffer.AsSpan())

            Assert.True(pictures, $"{name}: {frame} フレーム目の画が違う")

    frame

let private compareRuns (seen: int[]) (seed: int) (mapper: int) (prg16: int) (idleSkip: bool) (frames: int) : int =
    compareBytes seen $"seed={seed} mapper={mapper} idleSkip={idleSkip}" (rom seed mapper prg16) idleSkip frames

[<Fact>]
let ``でたらめなプログラムをまとめて回しても、1 命令ずつ回したのとコマごとに同じ状態になる`` () =
    let seen = Array.zeroCreate<int> 256
    let mutable frames = 0

    for mapper, prg16 in [ 0, 2; 1, 8; 2, 8; 4, 8; 5, 8; 24, 8; 69, 8 ] do
        for seed in 1..12 do
            frames <- frames + compareRuns seen seed mapper prg16 (seed % 3 = 0) 4

    let missing =
        official |> Array.filter (fun (op, _) -> seen.[int op] = 0) |> Array.map fst

    Assert.True((missing.Length = 0), sprintf "一度も通っていない命令: %A" missing)
    Assert.True(frames >= 150, $"比べたコマが {frames} しか無い")

let private bankSwitchRom (seed: int) : byte[] =
    let rng = Random seed
    let prg = Array.zeroCreate<byte> 0x20000
    rng.NextBytes prg

    let put (at: int) (code: int list) =
        code |> List.iteri (fun i b -> prg.[0x1E000 + at - 0xE000 + i] <- byte b)

    let store (low: int) (high: int) = [ 0x8D; low; high ]

    put
        0xE000
        ([ 0xA9; 0x90 ]
         @ store 0x00 0x20
         @ [ 0xA9; 0x1E ]
         @ store 0x01 0x20
         @ [ 0xA9; 0x20 + seed ]
         @ store 0x00 0xC0
         @ store 0x01 0xC0
         @ store 0x01 0xE0
         @ [ 0xA9; 0x40 ]
         @ store 0x17 0x40
         @ [ 0x58; 0x4C; 0x00; 0xE1 ])

    let turn (i: int) =
        [ 0xE8; 0x8A; 0x29; (if i % 4 = 0 then 0xC7 else 0x46 ||| (i &&& 1)) ]
        @ store 0x00 0x80
        @ [ 0x98; 0x69; 0x35; 0xA8 ]
        @ (if i % 3 = 0 then [ 0x8C; 0x01; 0x80 ] else store 0x01 0x80)
        @ [ 0xAD; i; 0x80; 0x6D; i; 0xA0; 0x6D; i; 0xC0; 0x9D; 0x00; 0x03 ]

    put 0xE100 (List.collect turn [ 0..11 ] @ [ 0x4C; 0x00; 0xE1 ])
    put 0xF000 ([ 0x48 ] @ store 0x00 0xE0 @ store 0x01 0xE0 @ [ 0xEE; 0x00; 0x02; 0x68; 0x40 ])
    put 0xFFFA [ 0x00; 0xF0; 0x00; 0xE0; 0x00; 0xF0 ]

    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 4uy; 0x40uy; 0uy |]

    let chr = Array.zeroCreate<byte> 0x8000
    rng.NextBytes chr
    Array.concat [ header; Array.zeroCreate 8; prg; chr ]

[<Fact>]
let ``バンクを切り替え続けるプログラムをまとめて回しても、1 命令ずつ回したのとコマごとに同じ状態になる`` () =
    let seen = Array.zeroCreate<int> 256

    for seed in 1..6 do
        for idleSkip in [ true; false ] do
            Assert.Equal(6, compareBytes seen $"seed={seed} idleSkip={idleSkip}" (bankSwitchRom seed) idleSkip 6)

    Assert.True(seen.[0x8D] > 10000 && seen.[0x40] > 100)

let private bankSwitchBus (select: byte) =
    match INes.parse (bankSwitchRom 1) with
    | Ok cart ->
        let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
        let bus = Bus.create cart (Mapper.create cart).Value (PpuState.create ()) ppuBus
        Bus.write bus 0x8000us select
    | Error e -> failwith $"{e}"

[<Theory>]
[<InlineData(0x8000, 0x06uy, 0x07uy, true)>]
[<InlineData(0x8000, 0x06uy, 0x46uy, true)>]
[<InlineData(0x8000, 0x06uy, 0x86uy, false)>]
[<InlineData(0x8001, 0x06uy, 0x05uy, true)>]
[<InlineData(0x9FFF, 0x07uy, 0x05uy, true)>]
[<InlineData(0x8001, 0x05uy, 0x05uy, false)>]
[<InlineData(0xA000, 0x06uy, 0x01uy, false)>]
[<InlineData(0xE001, 0x06uy, 0x01uy, false)>]
let ``画に関係ないバンクの切り替えだけ、画と音を待たせずに済ませる`` (address: int, select: byte, value: byte, quiet: bool) =
    let bus = bankSwitchBus select
    let taint = bus.IdleTaint
    bus.Lag <- 5
    bus.LagLimit <- 100
    Assert.Equal(quiet, Bus.switchPrgOnly bus (uint16 address) value)
    Assert.Equal(5, bus.Lag)
    Assert.Equal(100, bus.LagLimit)

    if quiet then
        let slow = Bus.write (bankSwitchBus select) (uint16 address) value
        Assert.Equal(slow.MapperLive, bus.MapperLive)
        Assert.Equal(value, bus.DataBus)
        Assert.NotEqual(taint, bus.IdleTaint)

        for a in 0x8000us .. 0x1000us .. 0xF000us do
            Assert.Equal(Bus.peek slow a, Bus.peek bus a)

        Assert.Equal<int[]>(Mapper.prgMap bus.MapperLive bus.CartridgeLive, bus.PrgMap)

[<Theory>]
[<InlineData(7, false)>]
[<InlineData(8, true)>]
let ``次の区切りまで 8 サイクル残っているときだけ、バンクの切り替えを待たせずに済ませる`` (room: int, quiet: bool) =
    let bus = bankSwitchBus 0x06uy
    let cpu = CpuState.create ()
    cpu.PC <- 0xE104us
    cpu.A <- 0x07uy
    let ctx = CpuStepContext.create cpu bus
    Bus.readValue bus 0xE104us |> ignore
    bus.Lag <- 0
    bus.LagLimit <- room
    Assert.Equal(quiet, QuietCpu.storeRegister ctx bus)
    Assert.Equal((if quiet then 0xE107us else 0xE104us), cpu.PC)
    Assert.Equal((if quiet then 4 else 0), bus.Lag)

let private withBoard (mapper: int) (submapper: int) (bytes: byte[]) : byte[] =
    bytes.[6] <- (bytes.[6] &&& 0x0Fuy) ||| byte ((mapper &&& 0x0F) <<< 4)
    bytes.[7] <- byte (mapper &&& 0xF0)

    if submapper > 0 then
        bytes.[7] <- bytes.[7] ||| 0x08uy
        bytes.[8] <- byte (submapper <<< 4)
        bytes.[10] <- 7uy

    bytes

let private boardBus (mapper: int) (submapper: int) =
    let bytes = withBoard mapper submapper (bankSwitchRom 1)

    match INes.parse bytes with
    | Ok cart ->
        let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
        Bus.create cart (Mapper.create cart).Value (PpuState.create ()) ppuBus
    | Error e -> failwith $"{e}"

let private prgBus (mapper: int) = boardBus mapper 0

let private picture (bus: BusState) =
    Mapper.currentMirror bus.MapperLive bus.CartridgeLive,
    List.ofArray (Mapper.chrBankOffsets bus.MapperLive bus.CartridgeLive),
    Mapper.chrProtected bus.MapperLive

let private sameSwitchesOn (mapper: int) (submapper: int) (pick: Random -> int) =
    let rng = Random mapper
    let quick = boardBus mapper submapper
    let slow = boardBus mapper submapper
    let mutable quiet = 0

    let mapper (bus: BusState) = SaveState.mapperToDto bus.MapperLive

    for step in 1..3000 do
        let address = uint16 (0x8000 + pick rng)

        let value =
            if rng.Next 4 = 0 then
                byte (rng.Next 256)
            else
                byte (rng.Next 16)

        let before = picture slow
        Bus.write slow address value |> ignore

        if Bus.switchPrgOnly quick address value then
            quiet <- quiet + 1
            Bus.passCycle quick address
            Assert.Equal(before, picture slow)
        else
            Bus.write quick address value |> ignore

        slow.CatchUpPpu()
        quick.CatchUpPpu()

        Assert.True((mapper slow = mapper quick), $"{step} 回目 {address:X4} <- {value:X2}")

        if Object.ReferenceEquals(quick.PrgMapMapper, quick.MapperLive) then
            let ram =
                Mapper.plainPrgRamAt quick.MapperLive quick.CartridgeLive quick.PpuBus.ChrRamSize

            Assert.Equal(ram, quick.CartRamAt)
            Assert.Equal<int[]>(Mapper.prgMap quick.MapperLive quick.CartridgeLive, quick.PrgMap)

    Assert.InRange(quiet, 100, 3000)

let private sameSwitches (mapper: int) (pick: Random -> int) = sameSwitchesOn mapper 0 pick

[<Theory>]
[<InlineData(1)>]
[<InlineData(155)>]
[<InlineData(2)>]
[<InlineData(94)>]
[<InlineData(4)>]
[<InlineData(69)>]
let ``待たせずに済ませた切り替えは、ふつうに書いたのと同じ状態になり、画の並びを変えない`` (mapper: int) =
    sameSwitches mapper (fun rng -> rng.Next 4 * 0x2000 + rng.Next 2)

[<Theory>]
[<InlineData(4)>]
[<InlineData(19)>]
[<InlineData(24)>]
[<InlineData(26)>]
[<InlineData(68)>]
[<InlineData(69)>]
let ``どの番地へ書いても、待たせずに済ませた切り替えは、ふつうに書いたのと同じ状態になる`` (mapper: int) =
    sameSwitches mapper (fun rng -> rng.Next 16 * 0x800 + rng.Next 4)

let private konamiLows =
    [| 0x00
       0x01
       0x02
       0x03
       0x04
       0x06
       0x08
       0x0C
       0x10
       0x20
       0x30
       0x40
       0x80
       0xC0 |]

let private konamiAddress (rng: Random) =
    0x8000 + rng.Next 8 * 0x1000 + konamiLows.[rng.Next konamiLows.Length]

[<Theory>]
[<InlineData(9, 0)>]
[<InlineData(10, 0)>]
[<InlineData(21, 0)>]
[<InlineData(21, 1)>]
[<InlineData(21, 2)>]
[<InlineData(22, 0)>]
[<InlineData(23, 0)>]
[<InlineData(23, 1)>]
[<InlineData(23, 2)>]
[<InlineData(23, 3)>]
[<InlineData(25, 0)>]
[<InlineData(25, 1)>]
[<InlineData(25, 2)>]
[<InlineData(25, 3)>]
[<InlineData(73, 0)>]
[<InlineData(75, 0)>]
[<InlineData(85, 0)>]
let ``VRC と MMC2・MMC4 のどの番地へ書いても、待たせずに済ませた切り替えは、ふつうに書いたのと同じ状態になる`` (mapper: int, submapper: int) =
    sameSwitchesOn mapper submapper (fun rng -> konamiAddress rng - 0x8000)

[<Theory>]
[<InlineData(9, 0, 0xA000, 0x01, 0x02)>]
[<InlineData(10, 0, 0xA000, 0x01, 0x02)>]
[<InlineData(22, 0, 0x8000, 0x01, 0x02)>]
[<InlineData(22, 0, 0xA000, 0x01, 0x02)>]
[<InlineData(23, 1, 0x8000, 0x01, 0x02)>]
[<InlineData(23, 1, 0xA000, 0x01, 0x02)>]
[<InlineData(23, 1, 0x9002, 0x00, 0x02)>]
[<InlineData(73, 0, 0xF000, 0x01, 0x02)>]
[<InlineData(75, 0, 0x8000, 0x01, 0x02)>]
[<InlineData(75, 0, 0xA000, 0x01, 0x02)>]
[<InlineData(75, 0, 0xC000, 0x01, 0x02)>]
[<InlineData(85, 0, 0x8000, 0x01, 0x02)>]
[<InlineData(85, 0, 0x8010, 0x01, 0x02)>]
[<InlineData(85, 0, 0x9000, 0x01, 0x02)>]
let ``VRC と MMC2・MMC4 のプログラムのバンクは、待たせずに切り替える`` (mapper: int, submapper: int, address: int, first: int, other: int) =
    let bus = boardBus mapper submapper

    for value in [ first; first; other; first ] do
        Assert.True(Bus.switchPrgOnly bus (uint16 address) (byte value))
        Assert.Equal<int[]>(Mapper.prgMap bus.MapperLive bus.CartridgeLive, bus.PrgMap)

[<Theory>]
[<InlineData(22, 0, 0x9000, 0x01, 0x00)>]
[<InlineData(22, 0, 0xB000, 0x01, 0x02)>]
[<InlineData(22, 0, 0xE003, 0x01, 0x02)>]
[<InlineData(23, 1, 0x9000, 0x02, 0x03)>]
[<InlineData(23, 1, 0x9002, 0x01, 0x00)>]
[<InlineData(23, 1, 0x9002, 0x01, 0x02)>]
[<InlineData(23, 1, 0xB000, 0x01, 0x02)>]
[<InlineData(23, 1, 0xB001, 0x01, 0x11)>]
[<InlineData(23, 1, 0xE003, 0x01, 0x02)>]
[<InlineData(85, 0, 0xA000, 0x01, 0x81)>]
[<InlineData(85, 0, 0xD010, 0x01, 0x02)>]
let ``VRC の絵のバンク・向き・カセットの RAM は、前と同じ値を書き直したときだけ待たせずに済ませる``
    (mapper: int, submapper: int, address: int, first: int, other: int)
    =
    let bus = boardBus mapper submapper
    Bus.write bus (uint16 address) (byte first) |> ignore
    Assert.True(Bus.switchPrgOnly bus (uint16 address) (byte first))
    Assert.False(Bus.switchPrgOnly bus (uint16 address) (byte other))

[<Theory>]
[<InlineData(9, 0xB000)>]
[<InlineData(9, 0xF000)>]
[<InlineData(10, 0xB000)>]
[<InlineData(10, 0xF000)>]
[<InlineData(21, 0xF000)>]
[<InlineData(23, 0xF000)>]
[<InlineData(25, 0xF000)>]
[<InlineData(73, 0x8000)>]
[<InlineData(73, 0xC000)>]
[<InlineData(73, 0xD000)>]
[<InlineData(75, 0x9000)>]
[<InlineData(75, 0xE000)>]
[<InlineData(75, 0xF000)>]
[<InlineData(85, 0x9010)>]
[<InlineData(85, 0x9030)>]
[<InlineData(85, 0xE000)>]
[<InlineData(85, 0xE010)>]
[<InlineData(85, 0xF000)>]
[<InlineData(85, 0xF010)>]
let ``割り込みと音源のレジスタは、同じ値を書き直しても画と音を待つ`` (mapper: int, address: int) =
    let bus = prgBus mapper

    for value in [ 0x01uy; 0x01uy; 0x02uy ] do
        Assert.False(Bus.switchPrgOnly bus (uint16 address) value)
        Bus.write bus (uint16 address) value |> ignore

let private konamiRom (seed: int) (mapper: int) (submapper: int) (acks: int list) : byte[] =
    let rng = Random(seed * 1000 + mapper)
    let prg = Array.zeroCreate<byte> 0x20000
    rng.NextBytes prg
    let mutable at = 0

    let emit (code: int list) =
        for b in code do
            prg.[0x1E000 + at] <- byte b
            at <- at + 1

    let store (value: int) (address: int) =
        emit [ 0xA9; value; 0x8D; address &&& 0xFF; address >>> 8 ]

    store 0x90 0x2000
    store 0x1E 0x2001
    store 0x40 0x4017
    emit [ 0x58 ]
    let top = 0xE000 + at
    let mutable last = 0

    while at < 0x1C00 do
        match rng.Next 8 with
        | 0 -> emit [ 0xAD; rng.Next 256; 0x80 + rng.Next 0x60; 0x8D; rng.Next 256; 0x03 ]
        | 1 -> emit [ 0xAD; rng.Next 256; 0x60; 0x8D; rng.Next 256; 0x04 ]
        | 2 -> emit [ 0xE6; 0x20; 0xA5; 0x20; 0x8D; rng.Next 256; 0x60 ]
        | _ ->
            let address = konamiAddress rng

            if rng.Next 3 > 0 then
                last <- rng.Next 256

            store last address

            if rng.Next 3 = 0 then
                emit [ 0x8D; address &&& 0xFF; address >>> 8 ]

    emit [ 0x4C; top &&& 0xFF; top >>> 8 ]
    let handler = 0xE000 + at
    emit [ 0x48 ]

    for address in acks do
        store 0 address

    emit [ 0xE6; 0x22; 0x68; 0x40 ]

    [ handler; 0xE000; handler ]
    |> List.iteri (fun i target ->
        prg.[0x1FFFA + i * 2] <- byte target
        prg.[0x1FFFB + i * 2] <- byte (target >>> 8))

    let chr = Array.zeroCreate<byte> 0x20000
    rng.NextBytes chr
    let header = Array.zeroCreate<byte> 16
    [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 16uy; 2uy |].CopyTo(header, 0)
    withBoard mapper submapper (Array.concat [ header; prg; chr ])

[<Theory>]
[<InlineData(9, 0, 0, 0)>]
[<InlineData(10, 0, 0, 0)>]
[<InlineData(21, 1, 0xF004, 0xF006)>]
[<InlineData(21, 2, 0xF080, 0xF0C0)>]
[<InlineData(22, 0, 0, 0)>]
[<InlineData(23, 1, 0xF002, 0xF003)>]
[<InlineData(23, 2, 0xF008, 0xF00C)>]
[<InlineData(23, 3, 0, 0)>]
[<InlineData(25, 1, 0xF001, 0xF003)>]
[<InlineData(25, 2, 0xF004, 0xF00C)>]
[<InlineData(25, 3, 0, 0)>]
[<InlineData(73, 0, 0xC000, 0xD000)>]
[<InlineData(75, 0, 0, 0)>]
[<InlineData(85, 0, 0xF000, 0xF010)>]
let ``VRC と MMC2・MMC4 のでたらめな切り替えをまとめて回しても、1 命令ずつ回したのとコマごとに同じ状態になる``
    (mapper: int, submapper: int, control: int, ack: int)
    =
    let seen = Array.zeroCreate<int> 256
    let acks = if control = 0 then [] else [ control; ack ]

    for seed in 1..4 do
        let name = $"mapper={mapper}.{submapper} seed={seed}"
        Assert.Equal(6, compareBytes seen name (konamiRom seed mapper submapper acks) (seed % 2 = 0) 6)

    Assert.True(seen.[0x8D] > 10000 && seen.[0x40] >= 20, $"STA {seen.[0x8D]}、RTI {seen.[0x40]}")

[<Theory>]
[<InlineData(4, 0x8000, 0x05, 0x8001, 0x11, 0x12)>]
[<InlineData(69, 0x8000, 0x07, 0xA000, 0x11, 0x12)>]
let ``絵のバンクは、前と同じ値を書き直したときだけ待たせずに済ませる`` (mapper: int, select: int, slot: int, data: int, first: int, other: int) =
    let bus = prgBus mapper
    Bus.write bus (uint16 select) (byte slot) |> ignore
    Bus.write bus (uint16 data) (byte first) |> ignore
    Assert.True(Bus.switchPrgOnly bus (uint16 data) (byte first))
    Assert.False(Bus.switchPrgOnly bus (uint16 data) (byte other))

[<Theory>]
[<InlineData(19, 0xE000, 0x01, 0x41)>]
[<InlineData(68, 0xF000, 0x01, 0x11)>]
let ``プログラムのバンクのほかも変わる書き込みは、画と音を待つ`` (mapper: int, address: int, first: int, other: int) =
    let bus = prgBus mapper
    Assert.True(Bus.switchPrgOnly bus (uint16 address) (byte first))
    Assert.False(Bus.switchPrgOnly bus (uint16 address) (byte other))

let private runSteps (seen: int[]) (name: string) (bytes: byte[]) (limit: int) =
    let m =
        match NesMachine.loadRomBytes bytes with
        | Ok m -> m
        | Error e -> failwith $"{name}: {e}"

    let steps = ResizeArray<struct (uint16 * int * uint16 * int * int * float)>()
    let mutable going = true

    while going && steps.Count < limit do
        let c = NesMachine.cpu m
        let pc = c.PC
        let op = int (NesMachine.peek m pc)
        seen.[op] <- seen.[op] + 1
        going <- ValueOption.isNone (NesMachine.stepInPlace m)

        let yxa = int c.A ||| (int c.X <<< 8) ||| (int c.Y <<< 16)
        steps.Add(struct (pc, op, c.PC, yxa, int c.P ||| (int c.SP <<< 8), c.Cycles))

    steps, state m

let private showStep (struct (pc: uint16, op: int, next: uint16, yxa: int, sp: int, cycles: float)) =
    $"PC={pc:X4} op={op:X2} -> PC={next:X4} YXA={yxa:X6} SP,P={sp:X4} CYC={cycles}"

[<Fact>]
let ``でたらめなプログラムを近道と表で回しても、1 命令ごとに同じ状態になる`` () =
    let fast = [| 0..255 |] |> Array.filter OpcodeTable.isFast
    let originals = fast |> Array.map OpcodeTable.entry
    let seen = Array.zeroCreate<int> 256
    let differ = ResizeArray<string>()

    let onTable (run: unit -> _) =
        try
            for op, original in Array.zip fast originals do
                OpcodeTable.replace
                    op
                    (Some
                        { original.Value with
                            Execute = original.Value.Execute })

            Assert.DoesNotContain(true, Array.map OpcodeTable.isFast fast)
            run ()
        finally
            Array.iter2 OpcodeTable.replace fast originals

    for mapper, prg16 in [ 0, 2; 1, 8; 4, 8; 69, 8 ] do
        for seed in 1..100 do
            let name = $"seed={seed} mapper={mapper}"
            let bytes = rom seed mapper prg16
            let a, stateA = runSteps seen name bytes 20000
            let b, stateB = onTable (fun () -> runSteps seen name bytes 20000)
            let n = min a.Count b.Count

            match Seq.tryFind (fun i -> a.[i] <> b.[i]) (seq { 0 .. n - 1 }) with
            | Some i -> differ.Add $"{name} {i + 1} 命令目\n  近道 {showStep a.[i]}\n  表   {showStep b.[i]}"
            | None when a.Count <> b.Count -> differ.Add $"{name} 回した数 {a.Count} と {b.Count}"
            | None when stateA <> stateB -> differ.Add $"{name} 最後の状態"
            | None -> ()

    Assert.NotEmpty fast
    Assert.DoesNotContain(0, fast |> Array.map (fun op -> seen.[op]))
    Assert.True((differ.Count = 0), $"{differ.Count} 本で違う\n" + String.Join("\n", Seq.truncate 5 differ))

[<Theory>]
[<InlineData(1, 0xA2)>]
[<InlineData(2, 0xE8)>]
[<InlineData(3, 0x4C)>]
[<InlineData(4, 0xA5)>]
let ``まとめて回したあとに残る命令の番号は、最後に回した命令のもの`` (limit: int, opcode: int) =
    let cpu = CpuState.create ()
    cpu.PC <- 0x8000us
    let h = TestHarness.create cpu
    TestHarness.writeProgram h 0x8000us [| 0xA2uy; 0x10uy; 0xE8uy; 0x4Cuy; 0x00uy; 0xC0uy |]
    TestHarness.writeProgram h 0xC000us [| 0xA5uy; 0x10uy |]
    let bus = h.Ctx.Bus
    Bus.readValue bus 0x8000us |> ignore
    bus.LagLimit <- 1000
    Assert.Equal(limit, QuietCpu.run h.Ctx bus 0 limit)
    Assert.Equal(byte opcode, h.Ctx.LastOpcode)

let private inxLoop () =
    let cpu = CpuState.create ()
    cpu.PC <- 0x8000us
    let h = TestHarness.create cpu
    TestHarness.writeProgram h 0x8000us [| 0xE8uy; 0x4Cuy; 0x00uy; 0x80uy |]
    Bus.readValue h.Ctx.Bus 0x8000us |> ignore
    h.Ctx.Bus.Lag <- 0
    h.Ctx.Bus.LagLimit <- 1000
    h

[<Fact>]
let ``バンクの表が ROM からはみ出すときと、8KB の倍数でないときは、まとめて回さない`` () =
    let prgLength = (inxLoop ()).Ctx.Bus.CartridgeLive.PrgRom.Length

    for slot in 0..3 do
        for bad in [ -1; 0x1000; prgLength - 0x1FFF ] do
            let h = inxLoop ()

            if slot = 0 then
                TestHarness.writeProgram h 0xA000us [| 0xE8uy; 0x4Cuy; 0x00uy; 0xA0uy |]
                h.Ctx.Cpu.PC <- 0xA000us

            Assert.Equal(10, QuietCpu.run h.Ctx h.Ctx.Bus 0 10)
            h.Ctx.Bus.PrgMap.[slot] <- bad
            Assert.Equal(10, QuietCpu.run h.Ctx h.Ctx.Bus 10 20)

[<Theory>]
[<InlineData(0, Int32.MaxValue, 1000000)>]
[<InlineData(7, Int32.MaxValue, Int32.MaxValue)>]
[<InlineData(0, 40000, 1000000)>]
[<InlineData(5, 6, 1000)>]
let ``大きな上限を渡しても、返した命令数とサイクルが合う`` (from: int, limit: int, lagLimit: int) =
    let h = inxLoop ()
    let bus = h.Ctx.Bus
    bus.LagLimit <- lagLimit
    let before = h.Ctx.Cpu.Cycles
    let count = QuietCpu.run h.Ctx bus from limit - from
    let cycles = count / 2 * 5 + count % 2 * 2
    Assert.InRange(count, min 10000 (limit - from), limit - from)
    Assert.Equal(cycles, bus.Lag)
    Assert.Equal(float cycles, h.Ctx.Cpu.Cycles - before)
    Assert.Equal((if count % 2 = 0 then 0x8000us else 0x8001us), h.Ctx.Cpu.PC)

[<Theory>]
[<InlineData(0, 10, 100, 0)>]
[<InlineData(0, 10, 0, 7)>]
[<InlineData(10, 10, 0, 1000)>]
let ``命令かサイクルの余りが無いときは、1 命令も回さない`` (from: int, limit: int, lag: int, lagLimit: int) =
    let h = inxLoop ()
    h.Ctx.Bus.Lag <- lag
    h.Ctx.Bus.LagLimit <- lagLimit
    Assert.Equal(from, QuietCpu.run h.Ctx h.Ctx.Bus from limit)
    Assert.Equal(lag, h.Ctx.Bus.Lag)

[<Fact>]
let ``まとめて回せない命令の手前で止まったら、残る命令の番号は最後に回した命令のもの`` () =
    let h = inxLoop ()
    TestHarness.writeProgram h 0x8000us [| 0xC8uy; 0xE8uy; 0x00uy |]
    Assert.Equal(2, QuietCpu.run h.Ctx h.Ctx.Bus 0 10)
    Assert.Equal(0x8002us, h.Ctx.Cpu.PC)
    Assert.Equal(0xE8uy, h.Ctx.LastOpcode)

[<Theory>]
[<InlineData(0, 10, 1000)>]
[<InlineData(0, 10, 7)>]
[<InlineData(10, 10, 1000)>]
let ``PC が ROM の外にあるときは、余りがあっても無くても 1 命令も回さない`` (from: int, limit: int, lagLimit: int) =
    for pc in [ 0x0200us; 0x6000us; 0x7FFFus ] do
        let h = inxLoop ()
        h.Ctx.Bus.LagLimit <- lagLimit
        Array.fill h.PrgRom 0 h.PrgRom.Length 0xE8uy
        h.Ctx.Cpu.PC <- pc
        let cycles = h.Ctx.Cpu.Cycles
        Assert.Equal(from, QuietCpu.run h.Ctx h.Ctx.Bus from limit)
        Assert.Equal(0, h.Ctx.Bus.Lag)
        Assert.Equal(pc, h.Ctx.Cpu.PC)
        Assert.Equal(cycles, h.Ctx.Cpu.Cycles)

let private countdown (at: uint16) (entry: uint16) (code: byte[]) (a: byte) (x: byte) (y: byte) (lagLimit: int) =
    let cpu = CpuState.create ()
    cpu.PC <- entry
    cpu.A <- a
    cpu.X <- x
    cpu.Y <- y
    cpu.P <- 0x24uy
    let h = TestHarness.create cpu
    TestHarness.writeProgram h at code
    Bus.readValue h.Ctx.Bus 0x8000us |> ignore
    h.Ctx.Bus.Lag <- 0
    h.Ctx.Bus.LagLimit <- lagLimit
    h

let private registers (h: TestHarness) (steps: int) =
    let c = h.Ctx.Cpu
    $"steps={steps} A={c.A} X={c.X} Y={c.Y} SP={c.SP} P={c.P} PC={c.PC} cycles={c.Cycles} lag={h.Ctx.Bus.Lag} op={h.Ctx.LastOpcode}"

// 上限を 1 命令ずつ延ばして回せば、ループの残りはまとめられない。それと同じ所で同じ状態になること
[<Theory>]
[<InlineData(0xCAuy, 0xD0uy, 0xFDuy, 0x8010)>]
[<InlineData(0x88uy, 0xD0uy, 0xFDuy, 0x8010)>]
[<InlineData(0xCAuy, 0xD0uy, 0xFDuy, 0x80FD)>]
[<InlineData(0x88uy, 0xD0uy, 0xFDuy, 0x80FD)>]
[<InlineData(0xE8uy, 0xD0uy, 0xFDuy, 0x8010)>]
[<InlineData(0xCAuy, 0x10uy, 0xFDuy, 0x8010)>]
let ``数えるだけのループをまとめて進めても、1 命令ずつ回したのと同じ所で止まる`` (count: byte) (branch: byte) (offset: byte) (at: int) =
    let code =
        [| count; branch; offset; 0xE8uy; 0xC8uy; 0x4Cuy; byte at; byte (at >>> 8) |]

    for a, x, y in
        [ 0uy, 0uy, 0uy
          1uy, 1uy, 2uy
          0uy, 2uy, 1uy
          9uy, 9uy, 31uy
          0x80uy, 0xFFuy, 0x80uy ] do
        for entry in [ at; at + 1 ] do
            for limit in [ 1; 2; 3; 4; 5; 17; 64; 251; 252; 5000 ] do
                for lagLimit in [ 8; 9; 10; 11; 12; 13; 14; 15; 40; 341; 100000 ] do
                    let load () =
                        countdown (uint16 at) (uint16 entry) code a x y lagLimit

                    let slow = load ()
                    let mutable steps = 0
                    let mutable going = true

                    while going && steps < limit do
                        let next = QuietCpu.run slow.Ctx slow.Ctx.Bus steps (steps + 1)
                        Assert.InRange(next, steps, steps + 1)
                        going <- next > steps
                        steps <- next

                    let fast = load ()
                    let ran = QuietCpu.run fast.Ctx fast.Ctx.Bus 0 limit

                    Assert.Equal(
                        $"entry={entry:X4} limit={limit} lagLimit={lagLimit} " + registers slow steps,
                        $"entry={entry:X4} limit={limit} lagLimit={lagLimit} " + registers fast ran
                    )

let private acrossBanks (slotOfTail: int) (back: byte list) (entry: int) (lagLimit: int) =
    let h = inxLoop ()
    let map = h.Ctx.Bus.PrgMap
    let first = map.[0]
    map.[0] <- map.[1]
    map.[1] <- first
    let prg = h.PrgRom
    let tail = 0x8000 + slotOfTail * 0x2000

    let put (address: int) (code: byte list) =
        code
        |> List.iteri (fun i b ->
            let a = address + i
            prg.[map.[(a - 0x8000) >>> 13] + (a &&& 0x1FFF)] <- b)

    put (tail + 0x1FE0) (List.replicate 0x1D 0xC8uy)
    put (tail + 0x1FFD) [ 0xADuy; 0x10uy; 0x00uy ]

    if slotOfTail < 3 then
        put (tail + 0x2000) (0xE8uy :: back)

    h.Ctx.Cpu.PC <- uint16 entry
    h.Ctx.Bus.LagLimit <- lagLimit
    h

[<Fact>]
let ``8KB の境目をまたいでも、1 命令ずつ回したのと同じ所で止まる`` () =
    let jsr = [ 0x20uy; 0xF8uy; 0x9Fuy ]
    let bne = [ 0xD0uy; 0xF5uy ]

    for slot, back in [ 0, jsr; 0, bne; 3, [] ] do
        for low in 0x1FF8..0x1FFF do
            let entry = 0x8000 + slot * 0x2000 + low

            for limit in [ 1; 2; 5; 6; 7; 8; 9; 40; 1500 ] do
                for lagLimit in [ 8; 12; 20; 60; 100000 ] do
                    let slow = acrossBanks slot back entry lagLimit
                    let mutable steps = 0
                    let mutable going = true

                    while going && steps < limit do
                        let next = QuietCpu.run slow.Ctx slow.Ctx.Bus steps (steps + 1)
                        Assert.InRange(next, steps, steps + 1)
                        going <- next > steps
                        steps <- next

                    let fast = acrossBanks slot back entry lagLimit
                    let ran = QuietCpu.run fast.Ctx fast.Ctx.Bus 0 limit
                    let name = $"entry={entry:X4} limit={limit} lagLimit={lagLimit} "
                    Assert.Equal(name + registers slow steps, name + registers fast ran)
                    Assert.Equal<byte[]>(slow.Ctx.Bus.Ram, fast.Ctx.Bus.Ram)

                    if low <= 0x1FFD && lagLimit = 100000 then
                        let expected = if slot = 3 then min limit (0x1FFE - low) else limit
                        Assert.Equal(expected, ran)
                    elif low > 0x1FFD then
                        Assert.Equal(0, ran)

// $2006 を $2000 に向けてから、$2007 を積んだ RTS をくり返す。戻り先の 1 つ前の $2007 の空読みで VRAM の番地が進み、
// $2008 からは $2000 のバスに残った値が命令になる
[<Fact>]
let ``まとめて回しても、RTS は戻り先の 1 つ前の I/O を空読みする`` () =
    let prg = Array.zeroCreate<byte> 0x8000

    let code =
        [| 0xA2uy
           0xFFuy
           0x9Auy
           0xA0uy
           0x00uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xC8uy
           0xA9uy
           0x20uy
           0x48uy
           0xA9uy
           0x07uy
           0x48uy
           0xA9uy
           0x00uy
           0x60uy |]

    Array.blit code 0 prg 0 code.Length
    Array.blit [| 0x00uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x7FFA 6

    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0uy; 0uy |]

    let bytes =
        Array.concat [ header; Array.zeroCreate 8; prg; Array.zeroCreate 0x2000 ]

    let seen = Array.zeroCreate<int> 256
    Assert.Equal(4, compareBytes seen "RTS" bytes false 4)
    Assert.True(seen.[0x60] > 100, $"RTS が {seen.[0x60]} 回")

// $4110 からは、JMP が最後に読んだ $41 が命令になる。そのあと $0000 の 0 を読んで BRK に変わり、$8000 へ戻る
[<Fact>]
let ``まとめて回しても、open bus へ飛んだ JMP の最後の値が次の命令になる`` () =
    let prg = Array.zeroCreate<byte> 0x8000
    let code = [| 0xA2uy; 0xFFuy; 0x9Auy; 0xA9uy; 0x00uy; 0x4Cuy; 0x10uy; 0x41uy |]
    Array.blit code 0 prg 0 code.Length
    Array.blit [| 0x00uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x7FFA 6

    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0uy; 0uy |]

    let bytes =
        Array.concat [ header; Array.zeroCreate 8; prg; Array.zeroCreate 0x2000 ]

    let seen = Array.zeroCreate<int> 256
    Assert.Equal(4, compareBytes seen "JMP" bytes false 4)
    Assert.True(seen.[0x4C] > 100, $"JMP が {seen.[0x4C]} 回")

// UxROM は $6000〜$7FFF に何もつながっていない
let private openBusRom (code: byte[]) =
    let prg = Array.zeroCreate<byte> 0x8000
    Array.blit code 0 prg 0 code.Length
    Array.blit [| 0x00uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x7FFA 6
    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0x20uy; 0uy |]
    Array.concat [ header; Array.zeroCreate 8; prg; Array.zeroCreate 0x2000 ]

// 戻り先の 1 つ前の $60FF を空読みした $60 がバスに残り、$6100 では RTS が命令になる
[<Fact>]
let ``まとめて回しても、ページの終わりへ戻った RTS の次は、1 つ前のページの値が命令になる`` () =
    let code =
        [| 0xA2uy
           0xFFuy
           0x9Auy
           0xA9uy
           0x60uy
           0x48uy
           0xA9uy
           0xFFuy
           0x48uy
           0x60uy |]

    let seen = Array.zeroCreate<int> 256
    Assert.Equal(4, compareBytes seen "RTS $60FF" (openBusRom code) false 4)
    Assert.True(seen.[0x60] > 100, $"RTS が {seen.[0x60]} 回")
    Assert.Equal(0, seen.[0x61])

// $8002 から $7FF2 へ抜ける。$7FF2 は、分岐のオペランドの $F0 が残っていて BEQ になる
[<Fact>]
let ``まとめて回しても、分岐で open bus へ抜けた次の命令は 1 命令ずつ回したのと同じ`` () =
    let code = [| 0xF0uy; 0xF0uy; 0xA9uy; 0x00uy; 0xF0uy; 0xFAuy |]
    let seen = Array.zeroCreate<int> 256
    Assert.Equal(4, compareBytes seen "BEQ" (openBusRom code) false 4)
    Assert.True(seen.[0xF0] > 100, $"BEQ が {seen.[0xF0]} 回")

let private registerStores (seed: int) (mapper: int) : byte[] =
    let rng = Random seed
    let prg = Array.zeroCreate<byte> 0x8000
    let mutable i = 0

    let put (code: byte list) =
        for b in code do
            prg.[i] <- b
            i <- i + 1

    let store () =
        let op = [| 0x8Cuy; 0x8Duy; 0x8Euy |].[rng.Next 3]

        match rng.Next 8 with
        | 0
        | 1
        | 2 -> [ op; byte (rng.Next 0x10); 0x40uy ]
        | 3 ->
            [ op
              [| 0x10uy; 0x11uy; 0x12uy; 0x13uy; 0x15uy; 0x17uy |].[rng.Next 6]
              0x40uy ]
        | _ -> [ op; byte (rng.Next 256); byte (0x20 + rng.Next 0x20) ]

    let set (writes: (int * int) list) =
        for addr, value in writes do
            put [ 0xA9uy; byte value; 0x8Duy; byte addr; byte (addr >>> 8) ]

    let sunsoft (command: int) (value: int) = [ 0x8000, command; 0xA000, value ]

    match mapper with
    | 4 -> set [ 0xC000, 5; 0xC001, 0; 0xE001, 0 ]
    | 24 ->
        set [ 0xC000, 2; 0x9000, 0x3F; 0x9001, 0x40; 0x9002, 0x80 ]
        set [ 0xB000, 0x10; 0xB001, 0x30; 0xB002, 0x81; 0xF000, 0; 0xF001, 7 ]
    | 69 ->
        set (sunsoft 10 1 @ sunsoft 11 2)
        set [ 0xC000, 7; 0xE000, 0x38; 0xC000, 8; 0xE000, 0x0F; 0xC000, 0; 0xE000, 0x40 ]
        set (sunsoft 14 0 @ sunsoft 15 1 @ sunsoft 13 0x81)
    | _ -> ()

    put [ 0x58uy ]

    while i < 0x7F00 do
        match rng.Next 12 with
        | 0
        | 1 -> put [ 0xA9uy; byte (rng.Next 256) ]
        | 2 -> put [ 0xA2uy; byte (rng.Next 256) ]
        | 3 -> put [ 0xA0uy; byte (rng.Next 256) ]
        | 4 -> put [ 0x2Cuy; 0x02uy; 0x20uy ]
        | 5 -> put [ 0xA2uy; byte (1 + rng.Next 40); 0xCAuy; 0xD0uy; 0xFDuy ]
        | 6 -> put [ (if rng.Next 2 = 0 then 0x58uy else 0x78uy) ]
        | 7 -> put [ 0xE6uy; byte (rng.Next 256) ]
        | _ -> put (store ())

    put [ 0x4Cuy; 0x00uy; 0x80uy ]
    i <- 0x7F80
    put (store ())
    put [ 0x40uy ]
    i <- 0x7FC0

    match mapper with
    | 4 -> put [ 0x8Duy; 0x00uy; 0xE0uy; 0x8Duy; 0x01uy; 0xE0uy ]
    | 24 -> put [ 0x8Duy; 0x02uy; 0xF0uy ]
    | 69 -> set (sunsoft 15 1 @ sunsoft 13 0x81)
    | _ -> ()

    put (store ())
    put [ 0x40uy ]
    i <- 0x7FFA
    put [ 0x80uy; 0xFFuy; 0x00uy; 0x80uy; 0xC0uy; 0xFFuy ]

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           2uy
           1uy
           byte (mapper <<< 4)
           byte (mapper &&& 0xF0) |]

    Array.concat
        [ header
          Array.zeroCreate 8
          prg
          Array.init 0x2000 (fun _ -> byte (rng.Next 256)) ]

[<Fact>]
let ``PPU と APU のレジスタへ続けて書いても、1 命令ずつ回したのとコマごとに同じ状態になる`` () =
    let seen = Array.zeroCreate<int> 256
    let mutable frames = 0

    for mapper in [ 0; 4; 24; 69 ] do
        for seed in 1..12 do
            for idleSkip in [ false; true ] do
                frames <-
                    frames
                    + compareBytes seen $"stores seed={seed} mapper={mapper}" (registerStores seed mapper) idleSkip 6

    Assert.True(frames >= 480, $"比べたコマが {frames} しか無い")

    for op in [ 0x8C; 0x8D; 0x8E; 0x40 ] do
        Assert.True(seen.[op] > 100, $"%02X{op} が {seen.[op]} 回")

let private storeProgram (code: byte[]) =
    let cpu = CpuState.create ()
    cpu.PC <- 0x8000us
    cpu.A <- 0x11uy
    cpu.X <- 0x22uy
    cpu.Y <- 0x33uy
    let h = TestHarness.create cpu
    TestHarness.writeProgram h 0x8000us code
    Bus.readValue h.Ctx.Bus 0x8000us |> ignore
    h.Ctx.Bus.Lag <- 0
    h.Ctx.Bus.LagLimit <- 3
    h

[<Fact>]
let ``APU の音のレジスタへの書き込みを 1 命令で進め、続きをまとめて回せる余りを残す`` () =
    for low in [ 0x00uy; 0x0Buy; 0x0Fuy ] do
        let h = storeProgram [| 0x8Duy; low; 0x40uy |]
        Assert.True(QuietCpu.storeRegister h.Ctx h.Ctx.Bus)
        Assert.Equal(0x8003us, h.Ctx.Cpu.PC)
        Assert.Equal(0x11uy, h.Ctx.Bus.DataBus)
        Bus.replan h.Ctx.Bus
        Assert.True(h.Ctx.Bus.LagLimit > 20, $"$40%02X{low} のあとの余り {h.Ctx.Bus.LagLimit}")

[<Theory>]
[<InlineData(0x8Cuy, 0x33uy)>]
[<InlineData(0x8Duy, 0x11uy)>]
[<InlineData(0x8Euy, 0x22uy)>]
let ``PPU への書き込みを 1 命令で進める`` (opcode: byte) (value: byte) =
    let h = storeProgram [| opcode; 0x03uy; 0x3Fuy |]
    let before = h.Ctx.Cpu.Cycles
    Assert.True(QuietCpu.storeRegister h.Ctx h.Ctx.Bus)
    Assert.Equal(0x8003us, h.Ctx.Cpu.PC)
    Assert.Equal(4.0, h.Ctx.Cpu.Cycles - before)
    Assert.Equal(4, h.Ctx.Bus.Sync.BusAccessCount)
    Assert.Equal(opcode, h.Ctx.LastOpcode)
    Assert.Equal(value, h.Ctx.Bus.DataBus)
    Assert.Equal(value, h.Ctx.Bus.Ppu.OamAddr)

[<Fact>]
let ``PPU と APU の音のレジスタへの書き込みでないときと、割り込みや余りの都合があるときは進めない`` () =
    let refuses (name: string) (code: byte[]) (change: TestHarness -> unit) =
        let h = storeProgram code
        change h
        Assert.False(QuietCpu.storeRegister h.Ctx h.Ctx.Bus, name)
        Assert.Equal(0x8000us, h.Ctx.Cpu.PC)

    let sta = [| 0x8Duy; 0x03uy; 0x20uy |]
    refuses "$1F03" [| 0x8Duy; 0x03uy; 0x1Fuy |] ignore

    for low in [ 0x10uy; 0x14uy; 0x15uy; 0x16uy; 0x17uy ] do
        refuses $"$40%02X{low}" [| 0x8Duy; low; 0x40uy |] ignore

    refuses "$4103" [| 0x8Duy; 0x03uy; 0x41uy |] ignore
    refuses "$6003" [| 0x8Duy; 0x03uy; 0x60uy |] ignore
    refuses "LDA" [| 0xADuy; 0x03uy; 0x20uy |] ignore
    refuses "$8B" [| 0x8Buy; 0x03uy; 0x20uy |] ignore
    refuses "$8F" [| 0x8Fuy; 0x03uy; 0x20uy |] ignore
    refuses "STA zp" [| 0x85uy; 0x03uy; 0x20uy |] ignore
    refuses "余り 2" sta (fun h -> h.Ctx.Bus.LagLimit <- 2)
    refuses "NMI" sta (fun h -> h.Ctx.Cpu.NmiPending <- true)
    refuses "NMI の線" sta (fun h -> h.Ctx.Bus.Sync.LastNmi <- true)
    refuses "IRQ の遅れ" sta (fun h -> h.Ctx.Cpu.IrqDelay <- 1)
    refuses "I を飛ばす印" sta (fun h -> h.Ctx.Cpu.IrqBypassMask <- true)

// NMI が $10 の 0 と 1 を入れ替えるのを、BEQ のループと BNE のループで交互に待つ
let private zpWaits (load: byte) (at: int) =
    let prg = Array.zeroCreate<byte> 0x8000

    let put (address: int) (code: byte list) =
        code |> List.iteri (fun i b -> prg.[address - 0x8000 + i] <- b)

    let start =
        [ 0xA9uy; 0x1Euy; 0x8Duy; 0x01uy; 0x20uy ]
        @ [ 0xA9uy; 0x80uy; 0x8Duy; 0x00uy; 0x20uy; 0xA9uy; 0x01uy ]

    put 0x8000 (start @ [ 0x4Cuy; byte at; byte (at >>> 8) ])
    let store = [ 0x8Euy; 0x05uy; 0x20uy; 0xE8uy ]

    put
        at
        ([ load; 0x10uy; 0xF0uy; 0xFCuy ]
         @ store
         @ [ load; 0x10uy; 0xD0uy; 0xFCuy ]
         @ store
         @ [ 0xA9uy; 0x01uy; 0x4Cuy; byte at; byte (at >>> 8) ])

    put 0x9000 [ 0x48uy; 0xA5uy; 0x10uy; 0x49uy; 0x01uy; 0x85uy; 0x10uy; 0x68uy; 0x40uy ]
    put 0xFFFA [ 0x00uy; 0x90uy; 0x00uy; 0x80uy; 0x00uy; 0x90uy ]

    Array.concat
        [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 2uy; 1uy; 0uy; 0uy |]
          Array.zeroCreate 8
          prg
          Array.zeroCreate 0x2000 ]

[<Fact>]
let ``ゼロページを見て待つループをまとめて進めても、1 命令ずつ回したのとコマごとに同じ状態になる`` () =
    for load in [ 0xA5uy; 0xC5uy ] do
        for at in [ 0x8100; 0x81FD; 0x81FE; 0x81FF; 0x81F4; 0x81F5; 0x81F6; 0x81F7 ] do
            for idleSkip in [ false; true ] do
                let seen = Array.zeroCreate<int> 256
                let name = $"%02X{load} at=%04X{at} idleSkip={idleSkip}"
                Assert.Equal(12, compareBytes seen name (zpWaits load at) idleSkip 12)
                Assert.True(seen.[0xF0] > 2000 && seen.[0xD0] > 2000, $"{name}: 待っていない")

let private waitAt (pc: int) (load: byte) (branch: byte) (offset: byte) (p: byte) (lag: int) (lagLimit: int) =
    let cpu = CpuState.create ()
    cpu.PC <- uint16 pc
    cpu.P <- p
    let h = TestHarness.create cpu
    TestHarness.writeProgram h (uint16 (pc - 2)) [| load; 0x10uy; branch; offset |]
    Bus.readValue h.Ctx.Bus 0x8000us |> ignore
    h.Ctx.Bus.Lag <- lag
    h.Ctx.Bus.LagLimit <- lagLimit
    h

[<Fact>]
let ``待つループは、命令とサイクルの余りに収まるだけの周を進める`` () =
    for load in [ 0xA5uy; 0xC5uy ] do
        for branch, p in [ 0xF0uy, 0x26uy; 0xD0uy, 0x24uy ] do
            for pc, turn in [ 0x8110, 6; 0x81FD, 6; 0x81FE, 7; 0x8201, 7; 0x8202, 6 ] do
                for lag in [ 0; 5 ] do
                    for left in 0..60 do
                        for room in [ 0; 1; 2; 3; 9; 1000 ] do
                            let h = waitAt pc load branch 0xFCuy p lag (lag + left)
                            let before = h.Ctx.Cpu.Cycles
                            let turns = max 0 (min (room / 2) ((left - 8) / turn))
                            let steps = QuietCpu.spinWait h.Ctx h.Ctx.Bus room

                            Assert.Equal(
                                $"pc=%04X{pc} left={left} room={room} {turns * 2} {lag + turns * turn} {turns * turn} %04X{pc}",
                                $"pc=%04X{pc} left={left} room={room} {steps} {h.Ctx.Bus.Lag} {int (h.Ctx.Cpu.Cycles - before)} %04X{h.Ctx.Cpu.PC}"
                            )

[<Fact>]
let ``待つループでないときと、分岐しないときは進めない`` () =
    let refuses (name: string) (h: TestHarness) =
        let lag = h.Ctx.Bus.Lag
        Assert.True((QuietCpu.spinWait h.Ctx h.Ctx.Bus 1000 = 0), name)
        Assert.Equal(lag, h.Ctx.Bus.Lag)

    refuses "BEQ で Z が 0" (waitAt 0x8110 0xA5uy 0xF0uy 0xFCuy 0x24uy 0 1000)
    refuses "BNE で Z が 1" (waitAt 0x8110 0xA5uy 0xD0uy 0xFCuy 0x26uy 0 1000)
    refuses "BPL" (waitAt 0x8110 0xA5uy 0x10uy 0xFCuy 0x26uy 0 1000)
    refuses "LDX" (waitAt 0x8110 0xA6uy 0xF0uy 0xFCuy 0x26uy 0 1000)
    refuses "行き先が 1 つ手前" (waitAt 0x8110 0xA5uy 0xF0uy 0xFBuy 0x26uy 0 1000)
    refuses "行き先が 1 つ後ろ" (waitAt 0x8110 0xA5uy 0xF0uy 0xFDuy 0x26uy 0 1000)

    let ram = waitAt 0x8110 0xA5uy 0xF0uy 0xFCuy 0x26uy 0 1000
    ram.Ctx.Cpu.PC <- 0x0110us
    refuses "RAM にいる" ram

let private cartRamHigh = bytesWhere (fun b -> b >= 0x60uy && b < 0x80uy)

let private cartRamRom (seed: int) (mapper: int) (ram32: bool) : byte[] =
    let rng = Random(seed + 1000)
    let bytes = rom seed mapper 8
    let sizes = dict official
    let mutable i = 16

    while i < 16 + 8 * 0x4000 - 6 do
        let op = bytes.[i]
        let size = if sizes.ContainsKey op then sizes.[op] else 0

        if size = 2 && op <> 0x4Cuy && op <> 0x20uy && op <> 0x6Cuy && rng.Next 2 = 0 then
            bytes.[i + 2] <- cartRamHigh.[rng.Next cartRamHigh.Length]

        i <- i + 1 + size

    if mapper = 5 then
        // 起動してすぐ、RAM を書けるようにする。奇数の種では、$8000・$A000・$C000 のどれかにも RAM を出す
        let ramAt =
            if seed % 2 = 0 then
                0
            else
                1 + (seed + (if ram32 then 4 else 0)) % 7

        let windows =
            if ramAt = 0 then
                [ 0, 0x00 ]
            else
                (3, 0x00)
                :: [ for w in 0..2 ->
                         (if ramAt &&& (1 <<< w) <> 0 then
                              w + seed
                          else
                              0x80 + 2 * w + seed),
                         0x14 + w ]

        let opening =
            [| for value, low in windows @ [ 2, 0x02; 1, 0x03; seed, 0x13 ] do
                   yield! [| 0xA9uy; byte value; 0x8Duy; byte low; 0x51uy |] |]

        Array.blit opening 0 bytes (16 + 7 * 0x4000 + 0x2101) opening.Length

    if ram32 then
        bytes.[7] <- bytes.[7] ||| 0x08uy
        bytes.[10] <- 9uy

    if mapper = 1 && seed % 2 = 0 then
        bytes.[5] <- 0uy
        Array.sub bytes 0 (16 + 8 * 0x4000)
    else
        bytes

[<Fact>]
let ``カセットの RAM を読み書きするプログラムも、1 命令ずつ回したのとコマごとに同じ状態になる`` () =
    let seen = Array.zeroCreate<int> 256
    let mutable frames = 0

    for mapper in [ 0; 1; 4; 118; 155; 5; 69; 10; 18; 19; 21; 23; 24; 25; 26; 68; 73; 85 ] do
        for ram32 in [ false; true ] do
            for seed in 1..8 do
                let name = $"seed={seed} mapper={mapper} ram32={ram32}"
                frames <- frames + compareBytes seen name (cartRamRom seed mapper ram32) (seed % 4 = 0) 4

    Assert.True(frames >= 200, $"比べたコマが {frames} しか無い")

let private cartRamBus (mapper: Mapper.MapperState) (ramSize: int) (chrRom: int) (code: byte[]) =
    let cpu = CpuState.create ()
    cpu.PC <- 0x8000us
    cpu.A <- 0x5Auy
    cpu.X <- 0x31uy
    cpu.Y <- 0x47uy
    let prg = Array.zeroCreate<byte> 0x8000
    Array.blit code 0 prg 0 code.Length
    Array.blit code 0 prg 0x4000 code.Length

    let cart: Cartridge.Cartridge =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Ppu.Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = prg
          ChrRom = Array.zeroCreate chrRom
          PrgRam = Array.init ramSize (fun i -> byte (i * 7 + i / 0x2000 + 1)) }

    let bus =
        Bus.create cart mapper (Ppu.PpuState.create ()) (Ppu.PpuBus(cart.ChrRom, Ppu.Horizontal))

    // $10 と $30 の組から $6123 を引く
    bus.Ram.[0x10] <- 0x23uy
    bus.Ram.[0x11] <- 0x61uy
    bus.Ram.[0x20] <- 0xDCuy
    bus.Ram.[0x21] <- 0x60uy
    CpuStepContext.create cpu bus

let private cartRamCodes =
    [ "LDA abs", [| 0xADuy; 0x23uy; 0x61uy |]
      "LDA abs $5FF0", [| 0xADuy; 0xF0uy; 0x5Fuy |]
      "LDA abs $7F23", [| 0xADuy; 0x23uy; 0x7Fuy |]
      "LDA abs,X", [| 0xBDuy; 0xF2uy; 0x60uy |]
      "LDA (zp),Y", [| 0xB1uy; 0x20uy |]
      "LDA abs,X 境目", [| 0xBDuy; 0xF2uy; 0x5Fuy |]
      "LDA (zp,X)", [| 0xA1uy; 0xDFuy |]
      "LDA abs,Y", [| 0xB9uy; 0xDCuy; 0x60uy |]
      "LDX abs", [| 0xAEuy; 0x23uy; 0x61uy |]
      "LDX abs,Y", [| 0xBEuy; 0xDCuy; 0x60uy |]
      "LDY abs", [| 0xACuy; 0x23uy; 0x61uy |]
      "LDY abs,X", [| 0xBCuy; 0xF2uy; 0x60uy |]
      "LDY abs,X 境目なし", [| 0xBCuy; 0x02uy; 0x60uy |]
      "CMP (zp,X)", [| 0xC1uy; 0xDFuy |]
      "CMP abs", [| 0xCDuy; 0x23uy; 0x61uy |]
      "CMP (zp),Y", [| 0xD1uy; 0x20uy |]
      "CMP abs,Y", [| 0xD9uy; 0xDCuy; 0x60uy |]
      "CMP abs,X", [| 0xDDuy; 0xF2uy; 0x60uy |]
      "STA (zp,X)", [| 0x81uy; 0xDFuy |]
      "STY abs", [| 0x8Cuy; 0x23uy; 0x61uy |]
      "STA abs", [| 0x8Duy; 0x23uy; 0x61uy |]
      "STX abs", [| 0x8Euy; 0x23uy; 0x61uy |]
      "STA (zp),Y", [| 0x91uy; 0x20uy |]
      "STA abs,Y", [| 0x99uy; 0xDCuy; 0x60uy |]
      "STA abs,X", [| 0x9Duy; 0xF2uy; 0x60uy |]
      "ASL abs", [| 0x0Euy; 0x23uy; 0x61uy |]
      "ASL abs,X", [| 0x1Euy; 0xF2uy; 0x60uy |]
      "ROL abs", [| 0x2Euy; 0x23uy; 0x61uy |]
      "ROL abs,X", [| 0x3Euy; 0xF2uy; 0x60uy |]
      "LSR abs", [| 0x4Euy; 0x23uy; 0x61uy |]
      "LSR abs,X", [| 0x5Euy; 0xF2uy; 0x60uy |]
      "ROR abs", [| 0x6Euy; 0x23uy; 0x61uy |]
      "ROR abs,X", [| 0x7Euy; 0xF2uy; 0x60uy |]
      "DEC abs", [| 0xCEuy; 0x23uy; 0x61uy |]
      "DEC abs,X", [| 0xDEuy; 0xF2uy; 0x60uy |]
      "INC abs", [| 0xEEuy; 0x23uy; 0x61uy |]
      "INC abs,X", [| 0xFEuy; 0xF2uy; 0x60uy |] ]

let private writes = set [ "ST"; "AS"; "RO"; "LS"; "DE"; "IN" ]

let private mmc1 control chr0 chr1 prgBank : Mapper.Mapper1.State =
    { Mapper.Mapper1.initial with
        Control = control
        ChrBank0 = chr0
        ChrBank1 = chr1
        PrgBank = prgBank }

let private boards =
    [ "MMC4", 10, None, [], true
      "MMC5 バンク 0", 5, None, [ 0x5100, 0; 0x5102, 2; 0x5103, 1 ], true
      "MMC5 バンク 3", 5, None, [ 0x5100, 0; 0x5102, 2; 0x5103, 1; 0x5113, 3 ], true
      "MMC5 バンク 6", 5, None, [ 0x5100, 0; 0x5102, 2; 0x5103, 1; 0x5113, 6 ], true
      "MMC5 $5102 だけ", 5, None, [ 0x5100, 0; 0x5102, 2 ], false
      "MMC5 $5103 だけ", 5, None, [ 0x5100, 0; 0x5103, 1 ], false
      "SS88006", 18, None, [], true
      "ナムコ 163", 19, None, [], true
      "VRC3", 73, None, [], true
      "VRC4 入", 21, Some 1, [ 0x9004, 0x01 ], true
      "VRC4 切", 21, Some 1, [ 0x9004, 0x00 ], false
      "VRC2 1 ビット", 23, Some 3, [], false
      "VRC2 RAM", 25, Some 3, [], true
      "VRC6 入", 24, None, [ 0xB003, 0x80 ], true
      "VRC6 切", 24, None, [ 0xB003, 0x00 ], false
      "VRC7 入", 85, None, [ 0xE000, 0x80 ], true
      "VRC7 切", 85, None, [ 0xE000, 0x00 ], false
      "サンソフト 4 入", 68, None, [ 0xF000, 0x10 ], true
      "サンソフト 4 切", 68, None, [ 0xF000, 0x00 ], false
      "FME-7 RAM", 69, None, [ 0x8000, 0x08; 0xA000, 0xC0 ], true
      "FME-7 切", 69, None, [ 0x8000, 0x08; 0xA000, 0x40 ], false
      "FME-7 ROM", 69, None, [ 0x8000, 0x08; 0xA000, 0x01 ], false ]

let private boardState (mapper: int) (submapper: int option) (writes: (int * int) list) =
    let cart: Cartridge.Cartridge =
        { Header =
            { Mapper = mapper
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Ppu.Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = submapper }
          PrgRom = Array.zeroCreate 0x8000
          ChrRom = Array.zeroCreate 0x2000
          PrgRam = Array.zeroCreate 0x2000 }

    let first = (Mapper.Mapper.create cart).Value

    let write s (a, v) =
        match s with
        | Mapper.Mmc5 _ -> Mapper.Mapper.applyMmc5RegWrite s false (uint16 a) (byte v)
        | _ -> Mapper.Mapper.cpuWrite s cart (uint16 a) (byte v)

    first, List.fold write first writes

[<Fact>]
let ``カセットの RAM の読み書きは、どのマッパーの状態でも 1 命令ずつ回したのと同じになる`` () =
    let states =
        [ yield "NROM", Mapper.Nrom, Mapper.Nrom
          for control in [ 0x0Cuy; 0x1Cuy ] do
              for chr0 in [ 0uy; 0x04uy; 0x0Cuy; 0x10uy; 0x18uy ] do
                  for chr1 in [ 0uy; 0x10uy ] do
                      for prgBank in [ 0uy; 0x10uy ] do
                          let s = mmc1 control chr0 chr1 prgBank
                          let name = $"%02X{control} %02X{chr0} %02X{chr1} %02X{prgBank}"
                          yield $"MMC1 {name}", Mapper.Mmc1 Mapper.Mapper1.initial, Mapper.Mmc1 s
                          yield $"MMC1A {name}", Mapper.Mmc1a Mapper.Mapper1.initial, Mapper.Mmc1a s
          yield "UxROM", Mapper.Uxrom Mapper.Mapper2.initial, Mapper.Uxrom Mapper.Mapper2.initial
          for name, mapper, submapper, writes, _ in boards do
              let before, after = boardState mapper submapper writes
              yield name, before, after ]

    let withRam =
        boards
        |> List.choose (fun (name, _, _, _, ram) -> if ram then Some name else None)
        |> set

    let mutable quick = 0
    let mutable refused = 0

    for stateName, before, after in states do
        let ramSizes =
            [ 0; 0x800; 0x2000; 0x8000 ]
            |> List.filter (fun size -> size >= 0x2000 || not (stateName.StartsWith "FME-7"))

        for ramSize in ramSizes do
            for chrRom in [ 0; 0x2000 ] do
                for codeName, code in cartRamCodes do
                    let load () =
                        let ctx = cartRamBus before ramSize chrRom code
                        Bus.readValue ctx.Bus 0x8000us |> ignore
                        ctx.Bus.PpuLive.V <- 0x1000us
                        ctx.Bus.Mapper <- after
                        Bus.readValue ctx.Bus 0x8000us |> ignore
                        ctx.Bus.Lag <- 0
                        ctx.Bus.LagLimit <- 1000
                        ctx

                    let show (ctx: CpuStepContext) =
                        let c = ctx.Cpu
                        $"A={c.A} X={c.X} Y={c.Y} P={c.P} PC={c.PC} cycles={c.Cycles} op={ctx.LastOpcode}"

                    let name = $"{stateName} ram={ramSize:X} chr={chrRom:X} {codeName}"
                    let slow = load ()
                    Assert.True((Cpu.stepContext slow = ValueNone), name)
                    let fast = load ()
                    let taint = fast.Bus.IdleTaint
                    let steps = QuietCpu.run fast fast.Bus 0 1

                    if steps = 1 then
                        quick <- quick + 1
                        Assert.Equal($"{name}: {show slow}", $"{name}: {show fast}")
                        Assert.Equal<byte[]>(slow.Bus.CartridgeLive.PrgRam, fast.Bus.CartridgeLive.PrgRam)

                        if writes.Contains codeName[..1] then
                            Assert.True(fast.Bus.IdleTaint > taint, $"{name}: 書いたのに見張りに伝わらない")
                    else
                        refused <- refused + 1
                        Assert.Equal(0, steps)

                        let simple =
                            match after with
                            | Mapper.Nrom
                            | Mapper.Mmc1a _ -> codeName <> "LDA abs $5FF0" && ramSize >= 0x2000
                            | _ -> withRam.Contains stateName && codeName <> "LDA abs $5FF0" && ramSize >= 0x2000

                        Assert.False(simple, $"{name}: RAM があるのに降りた")

    Assert.True(quick > 1000 && refused > 1000, $"速い道 {quick}、降りた {refused}")

[<Fact>]
let ``MMC5 が $8000 からに RAM を出していても、ROM の窓の命令は 1 命令ずつ回したのと同じになる`` () =
    let codes =
        [ "LDA abs", (fun hi -> [| 0xADuy; 0x23uy; hi |]), true
          "LDA abs,X", (fun hi -> [| 0xBDuy; 0xF2uy; hi - 1uy |]), true
          "LDA (zp),Y", (fun _ -> [| 0xB1uy; 0x40uy |]), true
          "JMP (ind)", (fun hi -> [| 0x6Cuy; 0x40uy; hi |]), true
          "STA abs", (fun hi -> [| 0x8Duy; 0x23uy; hi |]), false
          "INC abs", (fun hi -> [| 0xEEuy; 0x23uy; hi |]), false ]

    let mutable quick = 0
    let mutable refused = 0

    for ramAt in 0..7 do
        for hi in [ 0x80uy; 0xA0uy; 0xC0uy; 0xE0uy ] do
            for pcWindow in 0..3 do
                for ramSize in [ 0x2000; 0x8000 ] do
                    for codeName, code, reads in codes do
                        let load () =
                            let before =
                                Mapper.Mmc5(Mapper.Mapper5.initial, Mapper.Mmc5Runtime(), Mapper.Mmc5Irq())

                            let ctx = cartRamBus before ramSize 0x2000 (code hi)
                            let bytes = ctx.Bus.CartridgeLive.PrgRom

                            for i in 0x1000 .. bytes.Length - 1 do
                                if i &&& 0x3FFF >= 0x10 then
                                    bytes.[i] <- byte (i * 5 + i / 0x2000)

                            ctx.Bus.Ram.[0x40] <- 0xDCuy
                            ctx.Bus.Ram.[0x41] <- hi - 1uy

                            let write s (a, v) =
                                Mapper.Mapper.applyMmc5RegWrite s false (uint16 a) (byte v)

                            ctx.Bus.Mapper <-
                                List.fold
                                    write
                                    before
                                    [ 0x5102, 2
                                      0x5103, 1
                                      for w in 0..3 do
                                          0x5114 + w,
                                          (if ramAt &&& (1 <<< w) <> 0 && w < 3 then
                                               w + 1
                                           else
                                               0x80 + (if w = pcWindow then 0 else 1 + w % 3)) ]

                            Bus.readValue ctx.Bus 0xE000us |> ignore
                            ctx.Cpu.PC <- uint16 (0x8000 + pcWindow * 0x2000)
                            ctx.Bus.Lag <- 0
                            ctx.Bus.LagLimit <- 1000
                            ctx

                        let show (ctx: CpuStepContext) =
                            let c = ctx.Cpu
                            $"A={c.A} P={c.P} PC={c.PC} cycles={c.Cycles} op={ctx.LastOpcode}"

                        let name = $"ram={ramAt} 宛先=%02X{hi}xx PC の窓={pcWindow} {ramSize:X} {codeName}"
                        let fast = load ()
                        let steps = QuietCpu.run fast fast.Bus 0 1
                        let onRam (w: int) = w < 3 && ramAt &&& (1 <<< w) <> 0
                        let target = (int hi - 0x80) / 0x20

                        if steps = 1 then
                            quick <- quick + 1
                            Assert.False(onRam pcWindow, name)
                            let slow = load ()
                            Assert.True((Cpu.stepContext slow = ValueNone), name)
                            Assert.Equal($"{name}: {show slow}", $"{name}: {show fast}")
                        else
                            refused <- refused + 1
                            let mustRun = reads && not (onRam pcWindow) && codeName = "LDA abs"
                            Assert.False(mustRun, $"{name}: ROM の窓なのに降りた")
                            Assert.False((codeName = "JMP (ind)" && not (onRam pcWindow) && target = 3), name)

    Assert.True(quick > 300 && refused > 300, $"速い道 {quick}、降りた {refused}")

[<Fact>]
let ``MMC5 が $8000 からに RAM を出しているとき、RAM の窓へ飛んだら速い道は止まる`` () =
    for ramAt in 1..7 do
        for target in 0..2 do
            for codeName, op in [ "JMP", 0x4Cuy; "JSR", 0x20uy ] do
                let before =
                    Mapper.Mmc5(Mapper.Mapper5.initial, Mapper.Mmc5Runtime(), Mapper.Mmc5Irq())

                let address = 0x8010 + target * 0x2000
                let ctx = cartRamBus before 0x8000 0x2000 [| op; 0x10uy; byte (address >>> 8) |]
                Array.fill ctx.Bus.CartridgeLive.PrgRom 0x2000 0x2000 0xEAuy
                let onRam w = ramAt &&& (1 <<< w) <> 0

                let write s (a, v) =
                    Mapper.Mapper.applyMmc5RegWrite s false (uint16 a) (byte v)

                ctx.Bus.Mapper <-
                    List.fold
                        write
                        before
                        [ 0x5102, 2
                          0x5103, 1
                          for w in 0..2 do
                              0x5114 + w, (if onRam w then w else 0x81)
                          0x5117, 0x80 ]

                Bus.readValue ctx.Bus 0xE000us |> ignore
                ctx.Cpu.PC <- 0xE000us
                ctx.Bus.Lag <- 0
                ctx.Bus.LagLimit <- 1000
                let steps = QuietCpu.run ctx ctx.Bus 0 4
                let expected = if onRam target then (1, address) else (4, address + 3)
                let name = $"ram={ramAt} {codeName} ${address:X4}"
                Assert.Equal($"{name}: {expected}", $"{name}: {(steps, int ctx.Cpu.PC)}")

[<Fact>]
let ``カセットに RAM が無い MMC5 で RAM の窓へ入っても、次の命令は 1 命令ずつ回したのと同じになる`` () =
    let entries =
        [ "JMP", 0xE000, [| 0x4Cuy; 0x10uy; 0xA0uy |]
          "JSR", 0xE000, [| 0x20uy; 0x10uy; 0xA0uy |]
          "LDA で窓の境目を越える", 0x9FFD, [| 0xADuy; 0x00uy; 0x00uy |] ]

    for codeName, entry, code in entries do
        for left in [ 0x00uy; 0xEAuy; 0xA9uy ] do
            let load () =
                let before =
                    Mapper.Mmc5(Mapper.Mapper5.initial, Mapper.Mmc5Runtime(), Mapper.Mmc5Irq())

                let ctx = cartRamBus before 0 0x2000 code
                Array.blit code 0 ctx.Bus.CartridgeLive.PrgRom 0x3FFD code.Length

                let write s (a, v) =
                    Mapper.Mapper.applyMmc5RegWrite s false (uint16 a) (byte v)

                ctx.Bus.Mapper <- List.fold write before [ 0x5114, 0x81; 0x5115, 0; 0x5116, 0x81; 0x5117, 0x80 ]

                Bus.readValue ctx.Bus 0xE000us |> ignore
                ctx.Cpu.PC <- uint16 entry
                ctx.Bus.Ram.[0] <- 0xE8uy
                ctx.Bus.DataBus <- left
                ctx.Bus.Lag <- 0
                ctx.Bus.LagLimit <- 1000
                ctx

            let step ctx =
                Assert.True((Cpu.stepContext ctx = ValueNone))

            let show (ctx: CpuStepContext) =
                let c = ctx.Cpu
                $"{codeName} {left}: A={c.A} X={c.X} P={c.P} PC={c.PC} SP={c.SP} op={ctx.LastOpcode} bus={ctx.Bus.DataBus}"

            let fast = load ()
            let slow = load ()

            if QuietCpu.run fast fast.Bus 0 1 = 0 then
                step fast

            step fast
            step slow
            step slow
            Assert.Equal(show slow, show fast)

let private latchRom (seed: int) (mapper: int) (between: int) : byte[] =
    let rng = Random(seed * 100 + mapper)
    let prg = Array.create<byte> 0x20000 0xEAuy
    let mutable at = 0

    let store (value: int) (address: int) =
        for b in [ 0xA9; value; 0x8D; address &&& 0xFF; address >>> 8 ] do
            prg.[0x1E000 + at] <- byte b
            at <- at + 1

    store 0x20 0x2006
    store 0x00 0x2006

    for _ in 1..256 do
        store ([| 0xFD; 0xFE; rng.Next 256; rng.Next 256 |].[rng.Next 4]) 0x2007

    store 0x3F 0x2006
    store 0x00 0x2006

    for color in 0..15 do
        store (color * 3 + 1) 0x2007

    store 0x00 0x2006
    store 0x00 0x2006
    store 0x10 0x2000
    store 0x0A 0x2001
    let top = 0xE000 + at

    while at < 0x1E00 do
        store 0 between
        store (rng.Next 32) (0xD000 + rng.Next 2 * 0x1000)

    prg.[0x1E000 + at .. 0x1E002 + at] <- [| 0x4Cuy; byte top; byte (top >>> 8) |]
    prg.[0x1FFFC..0x1FFFD] <- [| 0x00uy; 0xE0uy |]
    let chr = Array.zeroCreate<byte> 0x20000
    rng.NextBytes chr
    let header = Array.zeroCreate<byte> 16
    [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 16uy; byte (mapper <<< 4) |].CopyTo(header, 0)
    Array.concat [ header; prg; chr ]

[<Theory>]
[<InlineData(9)>]
[<InlineData(10)>]
let ``絵のバンクを書く前に取ったタイルは、書いたあとのバンクの絵にならない`` (mapper: int) =
    let pictures (rom: byte[]) =
        match NesEmulator.LoadRomBytes rom with
        | Ok emu ->
            [ for _ in 1..4 do
                  (emu :> IEmulator).RunFrame()
                  Array.copy (emu :> IEmulator).FrameBuffer ]
        | Error e -> failwith $"{e}"

    for seed in 1..10 do
        let often = pictures (latchRom seed mapper 0xA000)
        let rarely = pictures (latchRom seed mapper 0x0300)
        Assert.True(Array.distinct often.[3] |> Array.length = 4, $"seed={seed}: 画に 4 色が出ていない")

        for frame in 0..3 do
            let wrong =
                Array.fold2 (fun n a b -> if a = b then n else n + 1) 0 often.[frame] rarely.[frame]

            Assert.True((wrong = 0), $"mapper={mapper} seed={seed}: {frame} フレーム目が {wrong} 画素違う")
