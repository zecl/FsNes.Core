module FsNes.Core.Tests.Unit.Ppu.PpuOpenBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 書き込み専用のレジスタを読むと、PPU のバスに最後に乗った値（latch）が返る。$2002 は上 3 bit が状態、下 5 bit が latch
// latch は書いた値と、読んで返した値で替わり、約 600 ミリ秒で 0 に落ちる
// 出典: https://www.nesdev.org/wiki/PPU_registers と blargg ppu_open_bus

let private mkNromBus () : BusState =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (2 * 0x2000)
          ChrRom = Array.zeroCreate<byte> 0x2000
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus(cart.ChrRom, Horizontal)
    Bus.create cart Nrom (PpuState.create ()) ppuBus

// $2004（OAMDATA）は読めるので、ここには入らない
[<Theory>]
[<InlineData(0x2000us)>] // PPUCTRL
[<InlineData(0x2001us)>] // PPUMASK
[<InlineData(0x2003us)>] // OAMADDR
[<InlineData(0x2005us)>] // PPUSCROLL
[<InlineData(0x2006us)>] // PPUADDR
let ``write-only PPU レジスタの read は latch の現在値を返す`` (addr: uint16) =
    let bus = Bus.write (mkNromBus ()) 0x2001us 0x3Cuy
    let _, value = Bus.read bus addr
    value |> should equal 0x3Cuy

[<Fact>]
let ``$2007 write も latch を更新する（read だけでない）`` () =
    // $2006 で番地を置き、$2007 に書く
    let bus =
        mkNromBus ()
        |> fun b -> Bus.write b 0x2006us 0x20uy
        |> fun b -> Bus.write b 0x2006us 0x00uy
        |> fun b -> Bus.write b 0x2007us 0x5Auy

    let _, value = Bus.read bus 0x2000us
    value |> should equal 0x5Auy

[<Fact>]
let ``$2002 read は上位 3bit がステータス・下位 5bit が latch`` () =
    // VBlank が立っていれば、上は 0x80
    let bus = Bus.write (mkNromBus ()) 0x2001us 0x1Fuy

    let bus =
        { bus with
            PpuLive =
                { bus.Ppu with
                    Status = PpuState.VBlankFlag } }

    let _, value = Bus.read bus 0x2002us
    // 上 3 bit = 0x80、下 5 bit = 0x1F
    value |> should equal 0x9Fuy

[<Fact>]
let ``$2002 read の結果そのもので latch が更新される（クリア前の合成値）`` () =
    // 読むと同時に VBlank の旗は下りるが、latch に入るのは CPU に返した、下りる前の値
    let bus = Bus.write (mkNromBus ()) 0x2001us 0x1Fuy

    let bus =
        { bus with
            PpuLive =
                { bus.Ppu with
                    Status = PpuState.VBlankFlag } }

    let bus', status = Bus.read bus 0x2002us
    status |> should equal 0x9Fuy

    let _, latched = Bus.read bus' 0x2000us
    latched |> should equal 0x9Fuy

[<Fact>]
let ``$2004 read の返り値で latch が更新される`` () =
    let bus =
        mkNromBus ()
        |> fun b -> Bus.write b 0x2003us 0x10uy
        |> fun b -> Bus.write b 0x2004us 0x77uy
        |> fun b -> Bus.write b 0x2003us 0x10uy // OamAddr を戻す

    let bus', v = Bus.read bus 0x2004us
    v |> should equal 0x77uy

    let _, latched = Bus.read bus' 0x2005us
    latched |> should equal 0x77uy

[<Fact>]
let ``$2007 read は実際に返した値で latch を更新する（読み出しバッファの値ではない）`` () =
    // $2006 は 2 回で 1 つの番地なので、あいだにほかのレジスタの書き込みを挟むと、番地がずれることがある
    let bus =
        mkNromBus ()
        |> fun b -> Bus.write b 0x2006us 0x20uy // アドレス上位
        |> fun b -> Bus.write b 0x2006us 0x00uy // アドレス下位 → V = $2000
        |> fun b -> Bus.write b 0x2007us 0xABuy // VRAM $2000 = 0xAB
        |> fun b -> Bus.write b 0x2006us 0x20uy
        |> fun b -> Bus.write b 0x2006us 0x00uy // V を $2000 へ戻す

    // 1 回目は遅延バッファの中身
    let bus1, first = Bus.read bus 0x2007us
    Bus.read bus1 0x0000us |> ignore // 続けて読むと 2 回目は PPU が無視するので 1 サイクル空ける
    let bus2, second = Bus.read bus1 0x2007us
    second |> should equal 0xABuy

    let _, latched = Bus.read bus2 0x2000us
    latched |> should equal second
    // 同じ値だと、どちらで latch が替わったのか分からない
    first |> should not' (equal second)

[<Theory>]
[<InlineData(0x2002us)>] // 直接
[<InlineData(0x3FFAus)>] // ミラー（& 7 = 2）
let ``$2002 への write も latch を充電する（read-only レジスタでも I/O latch は埋まる）`` (addr: uint16) =
    // 出典: https://www.nesdev.org/wiki/PPU_registers 。読み出し専用の $2002 に書いても latch は替わり、状態は変わらない
    let bus = Bus.write (mkNromBus ()) addr 0x6Duy

    let _, value = Bus.read bus 0x2000us
    value |> should equal 0x6Duy

[<Fact>]
let ``PPU レジスタミラー（$2008-$3FFF）も同じ latch 経路を通る`` () =
    // $3FF9 は $2001 のミラー
    let bus = Bus.write (mkNromBus ()) 0x3FF9us 0x2Auy
    // $3FF8 は $2000 のミラー
    let _, value = Bus.read bus 0x3FF8us
    value |> should equal 0x2Auy

[<Fact>]
let ``Bus.peek は latch を変えない（デバッガの副作用なし契約）`` () =
    // 覗いただけで動きが変わると、デバッガで見るたびに結果が変わる
    let bus = Bus.write (mkNromBus ()) 0x2001us 0x3Cuy
    let before = bus.Ppu.OpenBus

    Bus.peek bus 0x2000us |> ignore
    Bus.peek bus 0x2002us |> ignore
    Bus.peek bus 0x2007us |> ignore

    bus.Ppu.OpenBus |> should equal before
    let _, value = Bus.read bus 0x2000us
    value |> should equal 0x3Cuy

// 載せないと、ロードした直後の最初の読みが、セーブした機械の続きと食い違う

[<Fact>]
let ``open bus latch は SaveState に載り、復元した直後の write-only read が同じ値を返す`` () =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 1
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 16384
          ChrRom = Array.zeroCreate<byte> 0x2000
          PrgRam = Array.zeroCreate<byte> 8192 }

    let machine = FsNes.Core.Emulator.NesMachine.fromCartridge cart Nrom
    let ppu0 = FsNes.Core.Emulator.NesMachine.ppu machine

    let machine' =
        FsNes.Core.Emulator.NesMachine.withDynamic
            (FsNes.Core.Emulator.NesMachine.cpu machine)
            { ppu0 with OpenBus = 0x3Cuy }
            (FsNes.Core.Emulator.NesMachine.mapper machine)
            (FsNes.Core.Emulator.NesMachine.apu machine)
            (FsNes.Core.Emulator.NesMachine.sync machine)
            machine

    let dto = FsNes.Core.Emulator.SaveState.toDto machine'
    let fresh = FsNes.Core.Emulator.NesMachine.fromCartridge cart Nrom

    match FsNes.Core.Emulator.SaveState.applyDto fresh dto with
    | Error e -> failwithf "applyDto failed: %s" e
    | Ok restored ->
        (FsNes.Core.Emulator.NesMachine.ppu restored).OpenBus |> should equal 0x3Cuy

        let bus =
            Bus.create cart Nrom (FsNes.Core.Emulator.NesMachine.ppu restored) (PpuBus(cart.ChrRom, Horizontal))

        let _, v = Bus.read bus 0x2000us
        v |> should equal 0x3Cuy
// パレットの RAM は 6 bit で、読むと上 2 bit には latch が出る。白黒は下 6 bit の中だけに効くので、PpuTintTests で別に見る
// 出典: https://www.nesdev.org/wiki/PPU_registers

/// パレット $3F00 に書き、latch を latchValue にしたバス。
/// $2006 と $2007 の書き込みも latch を替えるので、latch は番地を置いたあとで入れる
let private mkPaletteBus (paletteValue: byte) (latchValue: byte) =
    mkNromBus ()
    |> fun b -> Bus.write b 0x2006us 0x3Fuy
    |> fun b -> Bus.write b 0x2006us 0x00uy // V = $3F00
    |> fun b -> Bus.write b 0x2007us paletteValue // パレット $3F00 へ書く（V は +1 される）
    |> fun b -> Bus.write b 0x2006us 0x3Fuy
    |> fun b -> Bus.write b 0x2006us 0x00uy // V を $3F00 へ戻す
    |> fun b -> Bus.write b 0x2000us latchValue // 最後に latch を入れる（bit2=0 なので、V の進みは 1 のまま）

[<Theory>]
[<InlineData(0xC0uy, 0xD5uy)>] // latch 上位 2bit = 11
[<InlineData(0x80uy, 0x95uy)>] // latch 上位 2bit = 10
[<InlineData(0x40uy, 0x55uy)>] // latch 上位 2bit = 01
[<InlineData(0x00uy, 0x15uy)>] // latch 上位 2bit = 00
let ``パレット read はパレット値 6bit と latch の上位 2bit を合成して返す`` (latchValue: byte) (expected: byte) =
    // 0xD5 の下 6 bit は 0x15。書いた値の上 2 bit は出てこない
    let bus = mkPaletteBus 0xD5uy latchValue
    let _, v = Bus.read bus 0x2007us
    v |> should equal expected

[<Theory>]
[<InlineData(0xC0uy, 0xD5uy)>]
[<InlineData(0x00uy, 0x15uy)>]
let ``パレット read の latch は【合成後】の値で更新される`` (latchValue: byte) (expected: byte) =
    let bus = mkPaletteBus 0xD5uy latchValue
    let bus', v = Bus.read bus 0x2007us
    v |> should equal expected

    let _, latched = Bus.read bus' 0x2005us
    latched |> should equal expected

[<Fact>]
let ``パレット read の合成は read buffer（下敷きの $2F00 側）を汚さない`` () =
    // 出典: blargg vram_access の 6 番と 7 番。バッファには、パレットの下にあるネームテーブルの値が入る
    let bus =
        mkNromBus ()
        |> fun b -> Bus.write b 0x2006us 0x2Fuy
        |> fun b -> Bus.write b 0x2006us 0x00uy // V = $2F00
        |> fun b -> Bus.write b 0x2007us 0x39uy // 下敷き $2F00 = 0x39
        |> fun b -> Bus.write b 0x2006us 0x3Fuy
        |> fun b -> Bus.write b 0x2006us 0x00uy // V = $3F00
        |> fun b -> Bus.write b 0x2000us 0xC0uy // latch 上位 2bit を立てる

    // このとき、バッファに 0x39 が入る
    let bus' = Bus.read bus 0x2007us |> fst

    // V はまだパレットの中（$3F01）なので、ふつうの VRAM へ移す。$2006 の書き込みはバッファを変えない
    let bus'' =
        bus'
        |> fun b -> Bus.write b 0x2006us 0x20uy
        |> fun b -> Bus.write b 0x2006us 0x00uy // V = $2000

    // 合成されていない 0x39 が出る
    let _, buffered = Bus.read bus'' 0x2007us
    buffered |> should equal 0x39uy

[<Theory>]
[<InlineData(0x00uy, 0x3Fuy)>] // latch 上位 2bit = 00 → 書いた 0xFF の上 2 bit は出ない
[<InlineData(0xC0uy, 0xFFuy)>] // latch 上位 2bit = 11
let ``パレットに 6bit を超える値を書いても read は 6bit + latch 上位 2bit になる`` (latchValue: byte) (expected: byte) =
    // 実機のパレット RAM は 6 bit しか無い。ここでは 8 bit のまま保存していて、読むときと描くときに 6 bit へ落とす
    let bus = mkPaletteBus 0xFFuy latchValue
    let _, v = Bus.read bus 0x2007us
    v |> should equal expected

[<Literal>]
let private DecayFrames = 36

let private passFrames (n: int) (bus: BusState) : unit =
    for _ in 1..n do
        PpuState.decayOpenBus bus.Ppu

let private readAt (bus: BusState) (addr: uint16) : byte = snd (Bus.read bus addr)

[<Fact>]
let ``latch は 36 コマたつと 0 に落ち、その 1 コマ前までは残る`` () =
    let bus = Bus.write (mkNromBus ()) 0x2001us 0xFFuy
    passFrames (DecayFrames - 1) bus
    readAt bus 0x2000us |> should equal 0xFFuy
    passFrames 1 bus
    readAt bus 0x2000us |> should equal 0uy

[<Fact>]
let ``書き込み専用のレジスタを読んでも、落ちるまでの時間は延びない`` () =
    let bus = Bus.write (mkNromBus ()) 0x2001us 0xFFuy

    for _ in 1..DecayFrames do
        readAt bus 0x2000us |> should equal 0xFFuy
        passFrames 1 bus

    readAt bus 0x2000us |> should equal 0uy

[<Fact>]
let ``$2004 を読むと、落ちるまでの時間を数え直す`` () =
    let bus = mkNromBus ()

    for a, v in [ 0x2003us, 0x10uy; 0x2004us, 0x77uy; 0x2003us, 0x10uy ] do
        Bus.write bus a v |> ignore

    passFrames (DecayFrames - 1) bus
    readAt bus 0x2004us |> should equal 0x77uy
    passFrames (DecayFrames - 1) bus
    readAt bus 0x2000us |> should equal 0x77uy

[<Fact>]
let ``$2002 を読み続けると、下位 5 ビットだけが落ちる`` () =
    let bus = Bus.write (mkNromBus ()) 0x2002us 0xFFuy
    bus.Ppu.Status <- 0x60uy

    for _ in 1..DecayFrames do
        readAt bus 0x2002us |> should equal 0x7Fuy
        passFrames 1 bus

    readAt bus 0x2000us |> should equal 0x60uy

[<Fact>]
let ``パレットを $2007 で読み続けると、上位 2 ビットだけが落ちる`` () =
    let bus = mkNromBus ()

    for a, v in [ 0x2006us, 0x3Fuy; 0x2006us, 0x00uy; 0x2007us, 0x2Auy; 0x2002us, 0xFFuy ] do
        Bus.write bus a v |> ignore

    for frame in 1..DecayFrames do
        bus.Ppu.V <- 0x3F00us
        bus.Ppu.FrameCount <- uint64 frame
        readAt bus 0x2007us |> should equal 0xEAuy
        passFrames 1 bus

    readAt bus 0x2000us |> should equal 0x2Auy

[<Fact>]
let ``コマの境目で年を 1 つ数える`` () =
    let ppu = PpuState.create ()
    PpuState.driveOpenBus ppu 0xFFuy
    ppu.Scanline <- PpuState.PreRenderScanline
    ppu.Cycle <- 340
    PpuTiming.advanceClock ppu |> ignore
    ppu.FrameCount |> should equal 1UL
    ppu.OpenBusAge |> should equal 0x010101

[<Fact>]
let ``落ちるまでの残りもステートに入り、残りの無い前の形のステートは 0 から数え直す`` () =
    let rom =
        Array.concat
            [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
              Array.zeroCreate 10
              Array.zeroCreate 16384
              Array.zeroCreate 8192 ]

    let powered () =
        match FsNes.Core.Emulator.NesMachine.loadRomBytes rom with
        | Ok m -> m
        | Error e -> failwith $"{e}"

    let machine = powered ()
    let ppu = FsNes.Core.Emulator.NesMachine.ppu machine
    PpuState.driveOpenBus ppu 0xFFuy

    for _ in 1..20 do
        PpuState.decayOpenBus ppu

    let bytes =
        FsNes.Core.Emulator.SaveState.serialize (FsNes.Core.Emulator.SaveState.toDto machine)

    let ageAfterLoad (bytes: byte[]) =
        FsNes.Core.Emulator.SaveState.deserialize bytes
        |> Result.bind (FsNes.Core.Emulator.SaveState.applyChecked (powered ()))
        |> function
            | Ok m -> (FsNes.Core.Emulator.NesMachine.ppu m).OpenBusAge
            | Error e -> failwith e

    ageAfterLoad bytes |> should equal 0x141414

    let node =
        System.Text.Json.Nodes.JsonNode.Parse(System.Text.Encoding.UTF8.GetString bytes)
        |> nonNull
        |> _.AsObject()

    node.Remove "OpenBusAge" |> should equal true

    ageAfterLoad (System.Text.Encoding.UTF8.GetBytes(node.ToJsonString()))
    |> should equal 0
