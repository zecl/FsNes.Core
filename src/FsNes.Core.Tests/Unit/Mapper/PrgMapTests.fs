module FsNes.Core.Tests.Unit.Mapper.PrgMapTests

open System
open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private cartOf (mapper: int) (prgSize: int) (seed: int) : Cartridge =
    let rng = Random(seed)
    let prg = Array.zeroCreate<byte> prgSize
    rng.NextBytes prg

    { Header =
        { Mapper = mapper
          PrgBanks = max 1 (prgSize / 0x4000)
          ChrBanks = 4
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> 0x8000
      PrgRam = Array.zeroCreate<byte> 8192 }

let private busWith (cart: Cartridge) (mapper: MapperState) : BusState =
    Bus.create cart mapper (PpuState.create ()) (PpuBus(cart.ChrRom, Horizontal))

let private busOf (cart: Cartridge) : BusState =
    busWith cart (Mapper.create cart |> Option.get)

let private mapped =
    [ 0, [ 0x4000; 0x8000 ]
      2, [ 0x20000; 0x40000 ]
      94, [ 0x20000 ]
      3, [ 0x8000 ]
      13, [ 0x8000 ]
      7, [ 0x20000; 0x40000 ]
      66, [ 0x10000; 0x20000 ]
      11, [ 0x20000 ]
      1, [ 0x8000; 0x40000; 0x80000 ]
      4, [ 0x20000; 0x80000 ]
      118, [ 0x80000 ]
      16, [ 0x20000; 0x40000 ]
      153, [ 0x80000 ]
      159, [ 0x20000 ]
      21, [ 0x20000 ]
      22, [ 0x20000 ]
      23, [ 0x20000; 0x40000 ]
      25, [ 0x20000 ]
      24, [ 0x40000 ]
      26, [ 0x40000 ]
      85, [ 0x80000 ]
      76, [ 0x20000 ]
      206, [ 0x20000 ]
      95, [ 0x20000 ]
      88, [ 0x20000 ]
      154, [ 0x20000 ]
      19, [ 0x40000 ]
      69, [ 0x40000 ]
      18, [ 0x40000 ]
      65, [ 0x40000 ]
      32, [ 0x40000 ]
      33, [ 0x40000 ]
      48, [ 0x40000 ]
      80, [ 0x20000 ]
      82, [ 0x20000 ]
      77, [ 0x20000 ]
      210, [ 0x40000 ]
      71, [ 0x6000; 0x40000 ]
      232, [ 0x40000 ]
      9, [ 0x6000; 0x20000 ]
      10, [ 0x6000; 0x40000 ]
      75, [ 0x6000; 0x20000 ]
      73, [ 0x6000; 0x20000 ]
      68, [ 0x2000; 0x6000; 0x40000 ]
      67, [ 0x2000; 0x6000; 0x20000 ]
      86, [ 0x20000 ]
      87, [ 0x8000 ]
      140, [ 0x20000 ]
      184, [ 0x8000 ]
      97, [ 0x40000 ]
      185, [ 0x8000 ]
      70, [ 0x20000 ]
      152, [ 0x20000 ]
      180, [ 0x20000 ]
      72, [ 0x20000 ]
      92, [ 0x20000 ]
      78, [ 0x20000 ]
      93, [ 0x20000 ]
      89, [ 0x20000 ]
      34, [ 0x20000 ]
      228, [ 0x180000 ] ]

[<Fact>]
let ``表を引く PRG の読みが、書き込みのたびにマッパーの読みと一致する`` () =
    for mapper, sizes in mapped do
        for size in sizes do
            let cart = cartOf mapper size (mapper * 7 + size)
            let bus = busOf cart
            Assert.Equal(4, (Mapper.prgMap bus.Mapper cart).Length)
            let rng = Random(mapper + size)

            for w in 0..1500 do
                let addr = uint16 (0x8000 + rng.Next 0x8000)
                Bus.write bus addr (byte (rng.Next 256)) |> ignore

                for _ in 0..15 do
                    let a = uint16 (0x8000 + rng.Next 0x8000)
                    let _, got = Bus.read bus a
                    let want = Mapper.cpuRead bus.Mapper bus.Cartridge a
                    Assert.True((want = got), $"mapper {mapper} PRG {size} 書き込み {w} 回目 ${int a:X4}")

[<Fact>]
let ``カートリッジを差し替えると、新しい PRG から読む`` () =
    let bus = busOf (cartOf 2 0x20000 1)
    Bus.write bus 0x8000us 3uy |> ignore
    Bus.read bus 0x8000us |> ignore
    let next = cartOf 2 0x40000 2
    bus.Cartridge <- next

    for a in [ 0x8000us; 0x9FFFus; 0xC000us; 0xFFFFus ] do
        let _, got = Bus.read bus a
        Assert.Equal(Mapper.cpuRead bus.Mapper next a, got)

[<Fact>]
let ``マッパーを差し替えると、まとめて進める上限が 0 に戻る`` () =
    let bus = busOf (cartOf 4 0x20000 5)
    bus.LagLimit <- 5
    bus.Mapper <- bus.Mapper
    Assert.Equal(5, bus.LagLimit)
    bus.Mapper <- Mapper.create (cartOf 4 0x20000 6) |> Option.get
    Assert.Equal(0, bus.LagLimit)

[<Fact>]
let ``表を使わないマッパーと、8KB の倍数でない PRG は、マッパーの読みに任せる`` () =
    let mmc5 = cartOf 5 0x20000 3
    Assert.Empty(Mapper.prgMap (Mapper.create mmc5 |> Option.get) mmc5)
    let small = cartOf 0 0x1000 4
    Assert.Empty(Mapper.prgMap Nrom small)
    let oeka = cartOf 96 0x20000 6
    Assert.Empty(Mapper.prgMap (Mapper.create oeka |> Option.get) oeka)

[<Fact>]
let ``MMC5 は、4 つの窓が全部 ROM のときだけ表を引き、RAM が出ている窓の読みも変わらない`` () =
    for size in [ 0x6000; 0x40000 ] do
        let plain = cartOf 5 size (size + 5)
        let rng = Random(size)
        let ram = Array.zeroCreate<byte> 0x8000
        rng.NextBytes ram
        let cart = { plain with PrgRam = ram }
        let bus = busOf cart
        let mutable rom = 0
        let mutable mixed = 0

        for w in 0..3000 do
            let addr = if rng.Next 6 = 0 then 0x5100 else 0x5113 + rng.Next 5
            let high = if rng.Next 3 > 0 then 0x80 else 0
            Bus.write bus (uint16 addr) (byte (rng.Next 128 ||| high)) |> ignore

            let windows =
                match bus.Mapper with
                | Mmc5(s, _, _) -> Mapper5.prgWindows s
                | other -> failwith $"MMC5 ではない {other}"

            for i in 0..15 do
                let struct (isRom, bank) = windows.[i &&& 3]
                let off = rng.Next 0x2000
                let from = if isRom then cart.PrgRom else ram
                let _, got = Bus.read bus (uint16 (0x8000 + (i &&& 3) * 0x2000 + off))
                let want = from.[bank % (from.Length / 0x2000) * 0x2000 + off]
                Assert.True((want = got), $"PRG {size:X} 書き込み {w} 回目 窓 {i &&& 3} ROM={isRom}")

            let all = windows |> Array.forall (fun (struct (isRom, _)) -> isRom)
            Assert.Equal((if all then 4 else 0), bus.PrgMap.Length)

            if all then rom <- rom + 1 else mixed <- mixed + 1

        Assert.True(rom > 300 && mixed > 300, $"ROM だけ {rom} 回、RAM 入り {mixed} 回")

[<Fact>]
let ``MMC3 の Banks の要素をその場で書き換えても、新しいバンクから読む`` () =
    for mapper, wrap in [ 4, Mmc3; 118, TxSRom ] do
        // Mapper4.initial.Banks は全部の機械で共有なので、じかに書くと並列のほかの試験の MMC3 まで変わる
        let banks = Array.copy Mapper4.initial.Banks

        let bus =
            busWith (cartOf mapper 0x20000 5) (wrap { Mapper4.initial with Banks = banks })

        Bus.read bus 0x8000us |> ignore
        Bus.read bus 0xA000us |> ignore

        banks.[6] <- 1uy
        banks.[7] <- 2uy

        for a in [ 0x8000us; 0x9FFFus; 0xA000us; 0xBFFFus ] do
            let _, got = Bus.read bus a
            Assert.Equal(Mapper.cpuRead bus.Mapper bus.Cartridge a, got)

    Assert.Equal<byte[]>(Array.zeroCreate 8, Mapper4.initial.Banks)

[<Fact>]
let ``レジスタが $6000 帯にあるマッパーも、バンクが動いたあとの読みが一致する`` () =
    // 16 の FCG-1/2 は Submapper 4 のときだけ選ばれる。80・82 のレジスタは $7EF0〜$7EFF、34 は $7FFD〜$7FFF だけ
    for mapper, sub, lo in
        [ 16, Some 4, 0x6000
          80, None, 0x7EF0
          82, None, 0x7EF0
          34, None, 0x7FF8
          86, None, 0x6000
          140, None, 0x6000 ] do
        let plain = cartOf mapper 0x20000 (mapper + 11)

        let cart =
            { plain with
                Header = { plain.Header with Submapper = sub } }

        let bus = busOf cart
        let rng = Random(mapper)
        let mutable last = Mapper.prgMap bus.Mapper cart
        let mutable moved = 0

        for w in 0..1500 do
            Bus.write bus (uint16 (lo + rng.Next(min 0x10 (0x8000 - lo)))) (byte (rng.Next 256))
            |> ignore

            let now = Mapper.prgMap bus.Mapper cart

            if now <> last then
                moved <- moved + 1
                last <- now

            for _ in 0..15 do
                let a = uint16 (0x8000 + rng.Next 0x8000)
                let _, got = Bus.read bus a
                let want = Mapper.cpuRead bus.Mapper bus.Cartridge a
                Assert.True((want = got), $"mapper {mapper} 書き込み {w} 回目 ${int a:X4}")

        Assert.True(moved >= 50, $"mapper {mapper} のバンクの並びが変わったのは {moved} 回")
