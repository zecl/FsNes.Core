module FsNes.Core.Tests.Unit.Bus.CycleIrqCatchUpBusTests

open Xunit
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
    bus.ApuBatched <- deferred
    bus

let private step (bus: BusState) (cycles: int) : unit =
    if cycles = 1 then
        Bus.read bus 0x0000us |> ignore
    else
        Bus.beginCpuStep bus 0us false |> ignore
        Bus.endCpuStep bus cycles |> ignore

let private writeBoth (slow: BusState) (fast: BusState) (writes: (uint16 * byte) list) : unit =
    for a, v in writes do
        Bus.write slow a v |> ignore
        Bus.write fast a v |> ignore

let private sameIrqCycles (mapper: int) (setup: (uint16 * byte) list) (ack: (uint16 * byte) list) (total: int) =
    let slow = newBus mapper false
    let fast = newBus mapper true
    writeBoth slow fast setup
    let sizes = [| 1; 2; 3; 1; 4; 7; 1; 5 |]
    let mutable n = 0
    let mutable i = 0
    let mutable rises = 0
    let mutable maxLag = 0

    while n < total do
        let k = sizes.[i % sizes.Length]
        step slow k
        step fast k
        n <- n + k
        i <- i + 1
        maxLag <- max maxLag fast.Lag
        let a = Bus.irqVisible slow
        Assert.Equal($"mapper {mapper} {n} {a}", $"mapper {mapper} {n} {Bus.irqVisible fast}")

        if a then
            rises <- rises + 1
            writeBoth slow fast ack

    fast.Settle()
    Assert.Equal(sprintf "%A" (SaveState.mapperToDto slow.Mapper), sprintf "%A" (SaveState.mapperToDto fast.Mapper))
    Assert.Equal(Mapper.expansionLevel slow.Mapper slow.Cartridge, Mapper.expansionLevel fast.Mapper fast.Cartridge)
    Assert.True(rises >= 2, $"mapper {mapper}: IRQ が {rises} 回しか立っていない")
    Assert.True(maxLag > 0, $"mapper {mapper}: 遅らせる道を一度も通っていない")

let private vrc4Reg (index: int) : uint16 =
    let v = Vrc.variantFor 21
    let a0 = if index &&& 1 <> 0 then 1 <<< v.A0Bits.[0] else 0
    let a1 = if index &&& 2 <> 0 then 1 <<< v.A1Bits.[0] else 0
    uint16 (0xF000 ||| a0 ||| a1)

[<Fact>]
let ``VRC4 の分周モード: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles 21 [ vrc4Reg 0, 0x00uy; vrc4Reg 1, 0x0Fuy; vrc4Reg 2, 0x03uy ] [ vrc4Reg 3, 0x00uy ] 8000

[<Fact>]
let ``VRC4 のサイクルモード: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles 21 [ vrc4Reg 0, 0x00uy; vrc4Reg 1, 0x0Fuy; vrc4Reg 2, 0x07uy ] [ vrc4Reg 3, 0x00uy ] 2000

[<Fact>]
let ``VRC3: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles
        73
        [ 0x8000us, 0x00uy
          0x9000us, 0x00uy
          0xA000us, 0x0Fuy
          0xB000us, 0x0Fuy
          0xC000us, 0x03uy ]
        [ 0xD000us, 0x00uy ]
        2000

[<Fact>]
let ``Bandai: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles 16 [ 0x800Bus, 0x00uy; 0x800Cus, 0x02uy; 0x800Aus, 0x01uy ] [ 0x800Aus, 0x01uy ] 3000

[<Fact>]
let ``Jaleco: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles
        18
        [ 0xE000us, 0x00uy
          0xE001us, 0x00uy
          0xE002us, 0x02uy
          0xE003us, 0x00uy
          0xF000us, 0x00uy
          0xF001us, 0x01uy ]
        [ 0xF000us, 0x00uy ]
        3000

[<Fact>]
let ``Irem: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles
        65
        [ 0x9005us, 0x02uy; 0x9006us, 0x00uy; 0x9004us, 0x00uy; 0x9003us, 0x80uy ]
        [ 0x9004us, 0x00uy; 0x9003us, 0x80uy ]
        3000

[<Fact>]
let ``Sunsoft3: IRQ の線が、遅らせる道でも毎サイクルの道と同じサイクルで立つ`` () =
    sameIrqCycles
        67
        [ 0xC800us, 0x02uy; 0xC800us, 0x00uy; 0xD800us, 0x10uy ]
        [ 0x8000us, 0x00uy
          0xD800us, 0x00uy
          0xC800us, 0x02uy
          0xC800us, 0x00uy
          0xD800us, 0x10uy ]
        3000

let private vrc6Audio: (uint16 * byte) list =
    [ 0x9000us, 0x3Fuy
      0x9001us, 0x10uy
      0x9002us, 0x80uy
      0xA000us, 0x8Auy
      0xA001us, 0x03uy
      0xA002us, 0x80uy
      0xB000us, 0x0Buy
      0xB001us, 0x05uy
      0xB002us, 0x80uy ]

[<Fact>]
let ``VRC6: IRQ の線と音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    sameIrqCycles 24 (vrc6Audio @ [ 0xF000us, 0x00uy; 0xF001us, 0x07uy ]) [ 0xF002us, 0x00uy ] 3000

[<Fact>]
let ``VRC6 の分周モード: IRQ の線と音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    sameIrqCycles 24 (vrc6Audio @ [ 0xF000us, 0xF0uy; 0xF001us, 0x03uy ]) [ 0xF002us, 0x00uy ] 20000

[<Fact>]
let ``VRC7: IRQ の線と音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    sameIrqCycles
        85
        [ 0x9018us, 0x30uy
          0x9038us, 0x10uy
          0x9018us, 0x10uy
          0x9038us, 0x80uy
          0x9018us, 0x20uy
          0x9038us, 0x30uy
          0xE018us, 0x00uy
          0xF000us, 0x07uy ]
        [ 0xF018us, 0x00uy ]
        3000

let private namco163Irq: (uint16 * byte) list =
    [ 0x5000us, 0x00uy; 0x5800us, 0xFFuy ]

[<Fact>]
let ``N163: IRQ の線と音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    let wave = [ for i in 0..15 -> 0x4800us, byte (i * 17) ]

    sameIrqCycles
        19
        ([ 0xE000us, 0x00uy; 0xF800us, 0x80uy ]
         @ wave
         @ [ 0xF800us, 0xF8uy
             0x4800us, 0x40uy
             0x4800us, 0x00uy
             0x4800us, 0x20uy
             0x4800us, 0x00uy
             0x4800us, 0xE0uy
             0x4800us, 0x00uy
             0x4800us, 0x00uy
             0x4800us, 0x0Fuy ]
         @ namco163Irq)
        namco163Irq
        3000

let private fme7Irq: (uint16 * byte) list =
    [ 0x8000us, 0x0Euy
      0xA000us, 0xFFuy
      0x8000us, 0x0Fuy
      0xA000us, 0x00uy
      0x8000us, 0x0Duy
      0xA000us, 0x81uy ]

[<Fact>]
let ``FME7: IRQ の線と音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    sameIrqCycles
        69
        ([ 0xC000us, 0x00uy
           0xE000us, 0x40uy
           0xC000us, 0x07uy
           0xE000us, 0x3Euy
           0xC000us, 0x08uy
           0xE000us, 0x0Fuy ]
         @ fme7Irq)
        fme7Irq
        3000

[<Fact>]
let ``MMC5: 音源が、遅らせる道でも毎サイクルの道と同じ`` () =
    let slow = newBus 5 false
    let fast = newBus 5 true

    writeBoth
        slow
        fast
        [ 0x5015us, 0x03uy
          0x5000us, 0x3Fuy
          0x5002us, 0x40uy
          0x5003us, 0x18uy
          0x5004us, 0x82uy
          0x5006us, 0x23uy
          0x5007us, 0x08uy ]

    let sizes = [| 1; 2; 3; 1; 4; 7; 1; 5 |]
    let mutable n = 0
    let mutable i = 0
    let mutable maxLag = 0

    while n < 60000 do
        let k = sizes.[i % sizes.Length]
        step slow k
        step fast k
        n <- n + k
        i <- i + 1
        maxLag <- max maxLag fast.Lag

        if i % 997 = 0 then
            fast.Settle()
            let a = Mapper.expansionLevel slow.Mapper slow.Cartridge
            Assert.Equal($"{n} {a}", $"{n} {Mapper.expansionLevel fast.Mapper fast.Cartridge}")

    fast.Settle()
    Assert.Equal(sprintf "%A" (SaveState.mapperToDto slow.Mapper), sprintf "%A" (SaveState.mapperToDto fast.Mapper))
    Assert.True(maxLag > 0, "MMC5: 遅らせる道を一度も通っていない")

[<Fact>]
let ``N163: 遅らせている途中で読んだカウンタと音の RAM が、毎サイクルの道と同じ`` () =
    let slow = newBus 19 false
    let fast = newBus 19 true

    writeBoth
        slow
        fast
        [ 0xE000us, 0x00uy
          0xF800us, 0xF8uy
          0x4800us, 0x40uy
          0x4800us, 0x00uy
          0x4800us, 0x20uy
          0x4800us, 0x00uy
          0x4800us, 0xE0uy
          0x4800us, 0x00uy
          0x4800us, 0x00uy
          0x4800us, 0x0Fuy
          0xF800us, 0x79uy
          0x5000us, 0x00uy
          0x5800us, 0x80uy ]

    let sizes = [| 1; 2; 3; 1; 4; 7; 1; 5 |]
    let mutable laggedReads = 0

    for i in 0..3000 do
        let k = sizes.[i % sizes.Length]
        step slow k
        step fast k

        if fast.Lag > 0 then
            laggedReads <- laggedReads + 1

        let addr =
            match i % 3 with
            | 0 -> 0x5000us
            | 1 -> 0x5800us
            | _ -> 0x4800us

        let a = Bus.readValue slow addr
        Assert.Equal($"{i} ${addr:X4} {a}", $"{i} ${addr:X4} {Bus.readValue fast addr}")

    Assert.True(laggedReads > 0, "N163: 遅らせている途中で一度も読んでいない")
