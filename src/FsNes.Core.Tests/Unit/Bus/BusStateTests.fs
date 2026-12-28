module FsNes.Core.Tests.Unit.Bus.BusStateTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private mkMmc3State () =
    let cart =
        { Header =
            { Mapper = 4
              PrgBanks = 4
              ChrBanks = 8
              Mirror = Vertical
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> (8 * 0x2000)
          ChrRom = Array.zeroCreate<byte> (8 * 0x2000)
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus(cart.ChrRom, Vertical)
    Bus.create cart (Mmc3 Mapper4.initial) (PpuState.create ()) ppuBus

let private write2006 (state: BusState) (value: byte) = Bus.write state 0x2006us value

// 出典: mmc3_test の clock_counter。A12 を 1 回立ち上げる
let private clockCounterOnce (state: BusState) =
    [ 0x00uy; 0x00uy; 0x10uy; 0x10uy; 0x00uy; 0x00uy ] |> List.fold write2006 state

let private mkState (prg: byte[]) =
    let ppu = PpuState.create ()
    let ppuBus = PpuBus([||], Horizontal)

    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = prg
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart Nrom ppu ppuBus

[<Fact>]
let ``BusState は RAM の書き込みと読み出しがラウンドトリップする`` () =
    let state = mkState [||]
    let state' = Bus.write state 0x0010us 0x42uy
    let _, value = Bus.read state' 0x0010us
    value |> should equal 0x42uy

[<Fact>]
let ``BusState は RAM を $0800 でミラーする`` () =
    let state = Bus.write (mkState [||]) 0x0010us 0xABuy
    let _, value = Bus.read state 0x0810us
    value |> should equal 0xABuy

[<Fact>]
let ``MMC1 の $8000 書き込みによる CHR bank 切り替えが PpuBus の読みに反映される`` () =
    // 各 4KB ブロックの先頭にブロック番号を書いた 32KB CHR-ROM
    let chr = Array.zeroCreate<byte> 0x8000

    for k in 0..7 do
        chr.[k * 0x1000] <- byte k

    let cart =
        { Header =
            { Mapper = 1
              PrgBanks = 2
              ChrBanks = 4
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate<byte> 0x8000
          ChrRom = chr
          PrgRam = Array.zeroCreate<byte> 8192 }

    let ppuBus = PpuBus(cart.ChrRom, Horizontal)
    let bus0 = Bus.create cart (Mmc1 Mapper1.initial) (PpuState.create ()) ppuBus

    // 初めは 8KB モードで、$0000 の窓は CHR の先頭（ブロック 0）
    ppuBus.Read(0x0000us) |> should equal 0uy

    // MMC1 のレジスタは 5 回の書き込みで決まる（下の bit から 1 つずつ）
    let write5 state addr value =
        [ 0..4 ]
        |> List.fold (fun s i -> Bus.write s addr (byte ((value >>> i) &&& 1))) state

    // Control に 0x10（CHR 4KB モード）→ ChrBank0 = 3
    let bus1 = write5 bus0 0x8000us 0x10
    let bus2 = write5 bus1 0xA000us 3

    // $0000 の窓が 4KB のバンク 3 を指す
    bus2.PpuBus.Read(0x0000us) |> should equal 3uy

[<Fact>]
let ``BusState は PRG-RAM $6000-$7FFF の書き込みと読み出しがラウンドトリップする`` () =
    // Mapper 0 は $6000-$7FFF をいつも読み書きできる
    let state = mkState [||]
    let state' = Bus.write state 0x6000us 0x37uy
    let state'' = Bus.write state' 0x7FFFus 0x99uy
    let _, lo = Bus.read state'' 0x6000us
    let _, hi = Bus.read state'' 0x7FFFus
    lo |> should equal 0x37uy
    hi |> should equal 0x99uy

[<Fact>]
let ``BusState は $8000 で PRG-ROM を読む`` () =
    let prg = Array.init 0x8000 (fun i -> byte i)
    let state = mkState prg
    let _, v0 = Bus.read state 0x8000us
    let _, v1 = Bus.read state 0x8001us
    let _, vff = Bus.read state 0x80FFus
    v0 |> should equal 0uy
    v1 |> should equal 1uy
    vff |> should equal 0xFFuy

[<Fact>]
let ``BusState は PPU $2006 書き込みの後 $2007 書き込みが VRAM 経由でラウンドトリップする`` () =
    let state =
        mkState [||]
        |> fun s -> Bus.write s 0x2006us 0x21uy
        |> fun s -> Bus.write s 0x2006us 0x00uy
        |> fun s -> Bus.write s 0x2007us 0x5Auy
        |> fun s -> Bus.write s 0x2006us 0x21uy
        |> fun s -> Bus.write s 0x2006us 0x00uy

    let state', _ = Bus.read state 0x2007us
    Bus.read state' 0x0000us |> ignore // 続けて読むと 2 回目は PPU が無視するので 1 サイクル空ける
    let _, data = Bus.read state' 0x2007us
    data |> should equal 0x5Auy

[<Fact>]
let ``BusState は PPU $2002 読み出しで VBlank フラグをクリアする`` () =
    let state =
        { mkState [||] with
            PpuLive =
                { (mkState [||]).Ppu with
                    Status = PpuState.VBlankFlag } }

    let state', _ = Bus.read state 0x2002us
    state'.Ppu.Status &&& PpuState.VBlankFlag |> should equal 0uy

[<Fact>]
let ``BusState は OAMDMA $4014 で RAM から OAM へ 256 バイトをコピーする`` () =
    let state =
        let filled =
            [ 0..255 ]
            |> List.fold (fun s i -> Bus.write s (0x0200us + uint16 i) (byte i)) (mkState [||])

        Bus.write filled 0x4014us 0x02uy

    state.Ppu.Oam.[0] |> should equal 0uy
    state.Ppu.Oam.[1] |> should equal 1uy
    state.Ppu.Oam.[255] |> should equal 255uy

// $0200 のページに 0〜255 を並べる
let private fillDmaPage (state: BusState) =
    [ 0..255 ]
    |> List.fold (fun s i -> Bus.write s (0x0200us + uint16 i) (byte i)) state

[<Fact>]
let ``OAMDMA は現在の OamAddr から書き始めて末尾で wrap する`` () =
    // OamAddr=0x10 で DMA すると byte0→Oam[0x10]・byte0xEF→Oam[0xFF]・byte0xF0→Oam[0x00]（wrap）。
    let state =
        mkState [||]
        |> fillDmaPage
        |> fun s -> Bus.write s 0x2003us 0x10uy // OamAddr = 0x10
        |> fun s -> Bus.write s 0x4014us 0x02uy // DMA page $02

    state.Ppu.Oam.[0x10] |> should equal 0x00uy // 先頭バイト
    state.Ppu.Oam.[0x11] |> should equal 0x01uy
    state.Ppu.Oam.[0xFF] |> should equal 0xEFuy // 0xFF-0x10 = 0xEF 番目
    state.Ppu.Oam.[0x00] |> should equal 0xF0uy // 0x100-0x10 = 0xF0 番目（wrap）

[<Fact>]
let ``OAMDMA は属性バイト（index&3=2）を 0xE3 でマスクする`` () =
    let state =
        mkState [||]
        |> fun s ->
            [ 0..255 ]
            |> List.fold (fun st i -> Bus.write st (0x0200us + uint16 i) 0xFFuy) s
        |> fun s -> Bus.write s 0x4014us 0x02uy // OamAddr=0 から DMA

    state.Ppu.Oam.[0] |> should equal 0xFFuy // Y（非マスク）
    state.Ppu.Oam.[1] |> should equal 0xFFuy // tile（非マスク）
    state.Ppu.Oam.[2] |> should equal 0xE3uy // 属性（bits2-4 マスク）
    state.Ppu.Oam.[3] |> should equal 0xFFuy // X（非マスク）
    state.Ppu.Oam.[6] |> should equal 0xE3uy // 2 体目の属性

[<Fact>]
let ``OAMDMA 256 バイト後は OamAddr が開始値へ戻る（256 増分で 1 周）`` () =
    let state =
        mkState [||]
        |> fillDmaPage
        |> fun s -> Bus.write s 0x2003us 0x10uy
        |> fun s -> Bus.write s 0x4014us 0x02uy

    state.Ppu.OamAddr |> should equal 0x10uy // 0x10 + 256 = 0x10（byte wrap）

[<Fact>]
let ``OAMDMA は 1 バイトごとに bus read を通し、PPU は 514 サイクル分進む`` () =
    // RAM を直に読むと、DMA のあいだの PPU・APU・DMC が進まなくなる
    // 書き込み 1、halt 1、get と put が 256 組で 514。この初期状態では、揃える 1 サイクルは入らない。出典: https://www.nesdev.org/wiki/DMA
    let start = mkState [||] |> fillDmaPage

    let dma = Bus.write start 0x4014us 0x02uy

    // 比べる相手: 同じ 514 回を、ふつうの read で回したときの PPU の位置
    let reference = [ 1..514 ] |> List.fold (fun s _ -> fst (Bus.read s 0x0200us)) start

    dma.Ppu.FrameCount |> should equal reference.Ppu.FrameCount
    dma.Ppu.Scanline |> should equal reference.Ppu.Scanline
    dma.Ppu.Cycle |> should equal reference.Ppu.Cycle

// 出典: https://www.nesdev.org/wiki/DMA 。DMC の reload DMA は put で止まる（halt + dummy + align + get = 4）
// $4014 の書き込みも put なら、OAM DMA の halt は get になり、揃える 1 サイクルが入って 514。get なら 513
let private dots (s: BusState) =
    int64 s.Ppu.FrameCount * 341L * 262L
    + int64 s.Ppu.Scanline * 341L
    + int64 s.Ppu.Cycle

/// 1 read ずつ進めて、5 サイクルかかった read（reload DMA の 4 + 1）を見つけ、その halt の EvenCycle を返す。
/// DMA は 4 サイクルなので、直後の偶奇が halt の偶奇と同じ。渡した s も進む
let private reloadHaltParity (s: BusState) : bool =
    let mutable found: bool option = None
    let mutable guard = 0

    while found.IsNone && guard < 2000 do
        let before = dots s
        Bus.read s 0x0000us |> ignore

        if int ((dots s - before) / 3L) = 5 then
            found <- Some s.Apu.EvenCycle

        guard <- guard + 1

    match found with
    | Some p -> p
    | None -> failwith "reload DMA（5 サイクルの read）が 2000 read の中に無い"

[<Fact>]
let ``$4014 の書き込みが DMC の reload DMA の halt と同じ偶奇なら 514、違えば 513`` () =
    let mutable s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
    s <- Bus.write s 0x4010us 0x0Fuy // 周期 54
    s <- Bus.write s 0x4012us 0x00uy
    s <- Bus.write s 0x4013us 0x10uy // 257 バイト
    s <- Bus.write s 0x4015us 0x10uy

    let haltParity = reloadHaltParity s

    s <- Bus.write s 0x4015us 0x00uy // 以後 DMC は取りに行かない

    for k in 0..3 do
        for _ in 1..k do
            s <- fst (Bus.read s 0x0000us)

        // 書き込みのサイクルの偶奇 = いまの値を 1 回反転したもの
        let writeParity = not s.Apu.EvenCycle
        let before = dots s
        s <- Bus.write s 0x4014us 0x02uy
        let cycles = int ((dots s - before) / 3L) - 1 // 書き込みの 1 サイクルを除く

        let expected = if writeParity = haltParity then 514 else 513

        if cycles <> expected then
            failwithf "k=%d: 書き込みの偶奇 %b / reload の halt %b で %d サイクル（期待 %d）" k writeParity haltParity cycles expected

// CPU は read でしか止まらない。要求が書き込みのサイクルで立つと、halt が次の read に遅れて put から get になり、4 が 3 になる
// 1 回目は read だけで進めて reload DMA が何回目の read で起きるかを測り、2 回目はその回だけ write にする
// 出典: https://www.nesdev.org/wiki/DMA と blargg の dma_timing.inc
[<Fact>]
let ``reload DMA の要求が書き込みのサイクルで立つと、halt は次の read に遅れて 3 サイクルになる`` () =
    let fresh () =
        let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4012us 0x00uy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        s

    // 1 回目：reload DMA が起きる read は何回目か（その前の read の数）
    let s1 = fresh ()
    let mutable before = 0
    let mutable found = -1

    while found < 0 && before < 2000 do
        let d = dots s1
        Bus.read s1 0x0000us |> ignore

        if int ((dots s1 - d) / 3L) = 5 then
            found <- before
        else
            before <- before + 1

    found |> should be (greaterThan 0)

    // 2 回目：その read を write にする
    let s2 = fresh ()

    for _ in 1..found do
        Bus.read s2 0x0000us |> ignore

    let addrBefore = FsNes.Core.Apu.Apu.dmcAddress s2.Apu
    let d = dots s2
    Bus.write s2 0x0000us 0uy |> ignore
    int ((dots s2 - d) / 3L) |> should equal 1
    FsNes.Core.Apu.Apu.dmcAddress s2.Apu |> should equal addrBefore

    let d = dots s2
    Bus.read s2 0x0000us |> ignore
    int ((dots s2 - d) / 3L) |> should equal 4
    FsNes.Core.Apu.Apu.dmcAddress s2.Apu |> should equal (addrBefore + 1us)

let private cyclesOf (s: BusState) (access: unit -> unit) : int =
    let d = dots s
    access ()
    int ((dots s - d) / 3L)

let private readRam (s: BusState) () = Bus.read s 0x0000us |> ignore

/// DMC のバッファが空く gap サイクル前に $4015 で音を止め、空くサイクルの直前まで進める
let private stopDmcBefore (gap: int) : BusState =
    let fresh () =
        let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4012us 0x00uy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        s

    let s1 = fresh ()

    let found =
        Seq.initInfinite (fun _ -> cyclesOf s1 (readRam s1)) |> Seq.findIndex ((=) 5)

    let s = fresh ()

    for _ in 1 .. found - gap do
        readRam s ()

    Bus.write s 0x4015us 0x00uy |> ignore

    for _ in 1 .. gap - 1 do
        cyclesOf s (readRam s) |> should equal 1

    s

// 1 サイクルの DMA は、書き込みと重なると起きない
[<Theory>]
[<InlineData(1, false, 4)>]
[<InlineData(2, false, 1)>]
[<InlineData(3, false, 1)>]
[<InlineData(4, false, 0)>]
[<InlineData(2, true, 0)>]
[<InlineData(3, true, 0)>]
let ``$4015 で止めた直後の DMC DMA は、残りのサイクル数で長さが変わる`` (gap: int, write: bool, halted: int) =
    let s = stopDmcBefore gap

    let access () =
        if write then
            Bus.write s 0x0000us 0uy |> ignore
        else
            readRam s ()

    cyclesOf s access |> should equal (1 + halted)
    cyclesOf s (readRam s) |> should equal 1

[<Theory>]
[<InlineData(2, 1)>]
[<InlineData(4, 0)>]
let ``1 サイクルの DMA は、命令の終わりの捨てるサイクルでも CPU を止める`` (gap: int, halted: int) =
    let s = stopDmcBefore gap
    s.Sync.BusAccessCount <- 0

    cyclesOf s (fun () -> Bus.endCpuStep s 1 |> ignore) |> should equal (1 + halted)

[<Theory>]
[<InlineData(2, 0x00)>]
[<InlineData(4, 0x80)>]
let ``1 サイクルの DMA が $2002 の read に重なると、VBlank の旗は先に下りる`` (gap: int, flag: int) =
    let s = stopDmcBefore gap
    s.Ppu.Status <- s.Ppu.Status ||| 0x80uy
    let _, value = Bus.read s 0x2002us
    int value &&& 0x80 |> should equal flag

[<Theory>]
[<InlineData(2, true)>]
[<InlineData(4, false)>]
let ``1 サイクルの DMA があった周は、待ちの早送りに使わない`` (gap: int, tainted: bool) =
    let s = stopDmcBefore gap
    let before = s.IdleTaint
    readRam s ()
    (s.IdleTaint <> before) |> should equal tainted

// DMC DMA の halt・dummy・align は、CPU が出していた read を繰り返すので、$2007 なら PPU のアドレスが余分に進む
// 上と同じ形で、reload DMA が起きる read を 2 回目だけ $2007 にする
// 出典: https://www.nesdev.org/wiki/DMA と blargg dma_2007_read
[<Fact>]
let ``$2007 の read に reload DMA が重なると、halt と dummy / alignment の分だけ PPU のアドレスが余分に進む`` () =
    let fresh () =
        let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4012us 0x00uy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        s

    // 1 回目：reload DMA が起きる read は何回目か
    let s1 = fresh ()
    let mutable before = 0
    let mutable found = -1

    while found < 0 && before < 2000 do
        let d = dots s1
        Bus.read s1 0x0000us |> ignore

        if int ((dots s1 - d) / 3L) = 5 then
            found <- before
        else
            before <- before + 1

    found |> should be (greaterThan 2)

    // 2 回目：V を $2000 に置いて（$2006 の書き込み 2 サイクル分だけ read を減らす）、その read を $2007 にする
    let s2 = fresh ()
    Bus.write s2 0x2006us 0x20uy |> ignore
    Bus.write s2 0x2006us 0x00uy |> ignore

    for _ in 1 .. found - 2 do
        Bus.read s2 0x0000us |> ignore

    let vBefore = int s2.Ppu.V
    let d = dots s2
    Bus.read s2 0x2007us |> ignore
    int ((dots s2 - d) / 3L) |> should equal 5
    // halt と align と本物の 3 回。dummy の read は halt の read から 3 ドットなので、PPU が無視する
    int s2.Ppu.V - vBefore |> should equal 3

    // 比べる相手: DMC が重ならない $2007 の read は 1 だけ進む（直前の read から 6 ドット空ける）
    Bus.read s2 0x0000us |> ignore
    let d = dots s2
    Bus.read s2 0x2007us |> ignore
    int ((dots s2 - d) / 3L) |> should equal 1
    int s2.Ppu.V - vBefore |> should equal 4

// 止まっているあいだの $4015 の読みも、フレームの割り込みの旗を下ろす。本物の読みのときには、もう消えている
[<Theory>]
[<InlineData(true, 5)>]
[<InlineData(false, 1)>]
let ``$4015 の read に reload DMA が重なると、フレームの割り込みの旗は先に下りる`` (overlap: bool, cycles: int) =
    let fresh () =
        let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4012us 0x00uy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        s

    let s1 = fresh ()

    let readCycles () =
        let d = dots s1
        Bus.read s1 0x0000us |> ignore
        int ((dots s1 - d) / 3L)

    let halted = Seq.initInfinite (fun _ -> readCycles ()) |> Seq.findIndex ((=) 5)

    let s2 = fresh ()

    for _ in 1 .. (if overlap then halted else halted - 1) do
        Bus.read s2 0x0000us |> ignore

    s2.Apu.FrameIrq <- true
    let d = dots s2
    let _, status = Bus.read s2 0x4015us
    int ((dots s2 - d) / 3L) |> should equal cycles
    status &&& 0x40uy |> should equal (if overlap then 0uy else 0x40uy)
    Bus.read s2 0x0000us |> ignore
    Bus.read s2 0x0000us |> ignore
    s2.Apu.FrameIrq |> should equal false

// 2 サイクル続けて読む命令（SLO など）は、put で始まると 2 回目が 0、get で始まると 2 回目も 1 になる
[<Theory>]
[<InlineData(true, 0x40)>]
[<InlineData(false, 0x00)>]
let ``$4015 を続けて読むと、1 回目が get のときだけ 2 回目もフレームの割り込みの旗が見える`` (firstOnGet: bool, second: int) =
    let s = mkState (Array.zeroCreate 0x8000)

    if s.Apu.EvenCycle = firstOnGet then
        Bus.read s 0x0000us |> ignore

    s.Apu.FrameIrq <- true
    let reads = [ for _ in 1..3 -> snd (Bus.read s 0x4015us) &&& 0x40uy ]
    reads |> should equal [ 0x40uy; byte second; 0uy ]

// CPU が $4000〜$401F で止まると、DMA の番地の下 5 ビットで選んだレジスタも読まれる。サンプルの値は $A0。
// コントローラーは A ボタンだけ押してあるので、1 つ目の読みは 1、2 つ目は 0 になる
[<Theory>]
[<InlineData(0x4000, 0x00, 0xA0, 0xA0, 0, 0, true)>]
[<InlineData(0x4000, 0x16, 0xA1, 0xA1, 1, 0, true)>]
[<InlineData(0x4000, 0x17, 0xA1, 0xA1, 0, 1, true)>]
[<InlineData(0x4000, 0x15, 0xA0, 0x70, 0, 0, false)>]
[<InlineData(0x401F, 0x36, 0xA1, 0xA1, 1, 0, true)>]
[<InlineData(0x4016, 0x00, 0xA0, 0xA0, 2, 0, true)>]
[<InlineData(0x4016, 0x16, 0xA1, 0xA1, 1, 0, true)>]
[<InlineData(0x4016, 0x17, 0xA0, 0xA1, 2, 1, true)>]
[<InlineData(0x4020, 0x16, 0xA0, 0xA0, 0, 0, true)>]
[<InlineData(0x0000, 0x15, 0x00, 0xA0, 0, 0, true)>]
let ``DMA の番地の下 5 ビットが、止まった CPU の番地とぶつかってレジスタを読む``
    (halted: int, low: int, seen: int, sample: int, reads1: int, reads2: int, irq: bool)
    =
    let prg = Array.zeroCreate 0x8000
    prg.[0x4000 + low] <- 0xA0uy

    let fresh () =
        let s = mkState prg
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4012us 0x00uy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        Bus.setInput s 0 1uy
        Bus.setInput s 1 1uy
        s

    let s1 = fresh ()

    let readCycles () =
        let d = dots s1
        Bus.read s1 0x0000us |> ignore
        int ((dots s1 - d) / 3L)

    let before = Seq.initInfinite (fun _ -> readCycles ()) |> Seq.findIndex ((=) 5)

    let s2 = fresh ()

    for _ in 1..before do
        Bus.read s2 0x0000us |> ignore

    s2.Apu.FrameIrq <- true
    s2.Apu.Dmc.SampleAddress <- 0xC000 + low
    let d = dots s2
    let _, value = Bus.read s2 (uint16 halted)
    int ((dots s2 - d) / 3L) |> should equal 5
    value |> should equal (byte seen)
    s2.Apu.Dmc.SampleBuffer |> should equal sample
    s2.Controllers.[0].ShiftIndex |> should equal reads1
    s2.Controllers.[1].ShiftIndex |> should equal reads2
    Bus.read s2 0x0000us |> ignore
    Bus.read s2 0x0000us |> ignore
    s2.Apu.FrameIrq |> should equal irq

[<Theory>]
[<InlineData(5, 2, true)>]
[<InlineData(5, 3, false)>]
[<InlineData(7, 1, false)>]
let ``捨てるサイクルをまとめて数えるのは、溜められる残りに収まるときだけ`` (lag: int, cycles: int, fits: bool) =
    let s = mkState (Array.zeroCreate 0x8000)
    s.Lag <- lag
    s.LagLimit <- 7
    s.Sync.BusAccessCount <- 1
    Bus.tryPass s cycles |> should equal fits
    s.Lag |> should equal (if fits then lag + cycles else lag)
    s.Sync.BusAccessCount |> should equal (if fits then 1 + cycles else 1)

// $2007 を読んでから 6 ドット以内の read は PPU が無視し、直前に返した値がまた返る。1 CPU サイクルは 3 ドット
// 出典: blargg double_2007_read
[<Fact>]
let ``$2007 を 2 サイクル続けて読むと 2 回目は無視され、1 サイクル空ければ読める`` () =
    let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
    // $2000 から 11 22 33 を書いておく
    Bus.write s 0x2006us 0x20uy |> ignore
    Bus.write s 0x2006us 0x00uy |> ignore

    for b in [ 0x11uy; 0x22uy; 0x33uy ] do
        Bus.write s 0x2007us b |> ignore

    Bus.write s 0x2006us 0x20uy |> ignore
    Bus.write s 0x2006us 0x00uy |> ignore
    Bus.read s 0x0000us |> ignore
    Bus.read s 0x2007us |> ignore // バッファを 11 で埋める。V = $2001
    Bus.read s 0x0000us |> ignore

    let _, first = Bus.read s 0x2007us // 11 を返し、バッファ ← 22、V = $2002
    let _, second = Bus.read s 0x2007us // 3 ドット後。無視されて open bus（11）のまま
    first |> should equal 0x11uy
    second |> should equal 0x11uy
    int s.Ppu.V |> should equal 0x2002

    Bus.read s 0x0000us |> ignore
    let _, third = Bus.read s 0x2007us // 6 ドット後。普通に読める
    third |> should equal 0x22uy
    int s.Ppu.V |> should equal 0x2003

// 増える数は DMC の要求が立った位置で決まる。途中なら 2、最後から 2 番目のバイトなら 1、最後なら 3。2 回取りに行けば 1 回目は途中なので 2 を足す
// 前の待ちの幅は、2 回目の reload（周期 × 8）が DMA の終わりに届く長さ（3424 + 513 と 432 + 513）。書き込みを含む素の長さは 515 か 514
// 出典: https://www.nesdev.org/wiki/DMA 。重なったときに OAM へ写る値は実機でも分かっていないので、変えないことにしている
[<Theory>]
[<InlineData(0x40uy, 3200)>]
[<InlineData(0x4Fuy, 900)>]
let ``OAM DMA の途中の DMC DMA は位置で 2 / 1 / 3 サイクル延ばす`` (rate: byte, kMax: int) =
    // DMC を鳴らさずに同じ DMA をした結果
    let expectedOam =
        (Bus.write (mkState (Array.zeroCreate 0x8000) |> fillDmaPage) 0x4014us 0x02uy).Ppu.Oam
        |> Array.copy

    let haltParity =
        let s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        Bus.write s 0x4010us 0x0Fuy |> ignore
        Bus.write s 0x4013us 0x10uy |> ignore
        Bus.write s 0x4015us 0x10uy |> ignore
        reloadHaltParity s

    let mutable seen = Set.empty

    for k in 0..kMax do
        let mutable s = mkState (Array.zeroCreate 0x8000) |> fillDmaPage
        s <- Bus.write s 0x4010us rate
        s <- Bus.write s 0x4012us 0x00uy
        s <- Bus.write s 0x4013us 0x01uy
        s <- Bus.write s 0x4015us 0x10uy

        for _ in 1..k do
            s <- fst (Bus.read s 0x0000us)

        let writeParity = not s.Apu.EvenCycle
        let dotsBefore = dots s
        let addrBefore = int (FsNes.Core.Apu.Apu.dmcAddress s.Apu)
        s <- Bus.write s 0x4014us 0x02uy
        let cycles = int ((dots s - dotsBefore) / 3L)

        let fetches =
            (int (FsNes.Core.Apu.Apu.dmcAddress s.Apu) - addrBefore + 0x10000) % 0x10000

        let bare = if writeParity = haltParity then 515 else 514
        let extra = cycles - bare

        let ok =
            match fetches with
            | 0 -> extra = 0
            | 1 -> extra >= 1 && extra <= 3
            | 2 -> extra >= 3 && extra <= 5
            | _ -> false

        if not ok then
            failwithf "rate=%02X k=%d: 長さ %d / 素の長さ %d / DMC %d 回 → 増え分 %d" rate k cycles bare fetches extra

        // 2 回取りに行ったときの 1 回目は途中（2）なので、最後の 1 回の分だけを数える
        if fetches > 0 then
            seen <- seen.Add(extra - 2 * (fetches - 1))

        if s.Ppu.Oam <> expectedOam then
            failwithf "rate=%02X k=%d: DMC %d 回で OAM の中身が変わった" rate k fetches

        if s.Sync.InOamDma then
            failwithf "rate=%02X k=%d: DMA のあとも InOamDma が立っている" rate k

    // 途中（2）と終わり際の 2 通り（1 と 3）が、どれも出ている
    seen |> should equal (Set.ofList [ 1; 2; 3 ])

[<Fact>]
let ``$2004 読みは OamAddr を進めない（書きのみ増分）`` () =
    let state =
        mkState [||]
        |> fun s -> Bus.write s 0x2003us 0x05uy
        |> fun s -> Bus.write s 0x2004us 0xABuy // Oam[5]=0xAB・OamAddr→0x06
        |> fun s -> Bus.write s 0x2003us 0x05uy // OamAddr を 5 に戻す

    let s1, v1 = Bus.read state 0x2004us
    v1 |> should equal 0xABuy
    s1.Ppu.OamAddr |> should equal 0x05uy // 読みで増えない

    let _, v2 = Bus.read s1 0x2004us
    v2 |> should equal 0xABuy // 2 回目も同じ

[<Fact>]
let ``MMC3 は $2006 の 1 回目の書き込みでは数えず、番地が v に移る 2 回目で数える`` () =
    let state = mkMmc3State ()
    state.Irq.SetLatch 0uy
    state.Irq.ScheduleReload()
    state.Irq.Enable()
    let s1 = write2006 state 0x10uy
    s1.Ppu.W |> should equal true
    s1.Ppu.T |> should equal 0x1000us
    s1.Irq.Pending |> should equal false
    let s2 = write2006 s1 0x00uy
    s2.Ppu.V |> should equal 0x1000us
    s2.Irq.Pending |> should equal true

// 出典: mmc3_test 1-clocking の clock_counter の列（00,00,10,00,00,00）
[<Fact>]
let ``MMC3 の $2006 clock_counter バイト列は $1000 で 1 回クロックする`` () =
    let mutable s =
        mkMmc3State ()
        |> fun st ->
            st.Irq.SetLatch 1uy
            st.Irq.ScheduleReload()
            st.Irq.Enable()
            st

    for v in [ 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x00uy; 0x00uy ] do
        s <- write2006 s v

    s.Irq.Pending |> should equal false

    let s' = write2006 (write2006 s 0x10uy) 0x00uy
    s'.Irq.Pending |> should equal true

// 出典: mmc3_test の begin_counter_test と、続く clock_counter
let private beginCounterTest (state: BusState) (latch: byte) =
    state
    |> clockCounterOnce
    |> clockCounterOnce
    |> fun st ->
        st.Irq.SetLatch latch
        st.Irq.ScheduleReload()
        st.Irq.Disable()
        st.Irq.Enable()
        st
    |> clockCounterOnce

// 出典: mmc3_test 3-A12 の 5 番と 6 番。カウンタを用意して V を $0FFF に置く
let private mkA12ReadWriteTestState () =
    mkMmc3State ()
    |> fun st -> beginCounterTest st 1uy
    |> fun st -> write2006 st 0x0Fuy
    |> fun st -> write2006 st 0xFFuy

// 出典: mmc3_test 3-A12 の 5 番。1 回の読みで A12 が 0 から 1 になる
[<Fact>]
let ``MMC3 は $0fff での $2007 読み出しで $1000 へインクリメントし A12 をクロックする`` () =
    let state = mkA12ReadWriteTestState ()
    state.Ppu.V |> should equal 0x0FFFus
    state.Irq.Pending |> should equal false

    let state', _ = Bus.read state 0x2007us
    state'.Irq.Pending |> should equal true

// 出典: mmc3_test 3-A12 の 6 番。1 回の書き込みで A12 が 0 から 1 になる
[<Fact>]
let ``MMC3 は $0fff での $2007 書き込みで $1000 へインクリメントし A12 をクロックする`` () =
    let state = mkA12ReadWriteTestState ()
    state.Irq.Pending |> should equal false

    let s' = Bus.write state 0x2007us 0x00uy
    s'.Irq.Pending |> should equal true

[<Fact>]
let ``BusState は PRG 読み出しで PPU sync を進める`` () =
    let prg = Array.init 0x4000 (fun i -> byte i)
    let state0 = mkState prg

    let state1, _ = Bus.read state0 0x8000us
    let state2, _ = Bus.read state1 0xC000us

    state2.Sync.BusAccessCount |> should equal 2

[<Fact>]
let ``BusState の RAM ミラー上限境界: $1FFF は $07FF と等しい`` () =
    let state = Bus.write (mkState [||]) 0x07FFus 0x5Cuy
    let _, value = Bus.read state 0x1FFFus
    value |> should equal 0x5Cuy

[<Fact>]
let ``BusState は RAM $0000 を $0800 $1000 $1800 でミラーする`` () =
    let state = Bus.write (mkState [||]) 0x0000us 0x3Duy
    let readAt a = Bus.read state a |> snd
    readAt 0x0800us |> should equal 0x3Duy
    readAt 0x1000us |> should equal 0x3Duy
    readAt 0x1800us |> should equal 0x3Duy

[<Fact>]
let ``BusState の PPU レジスタミラー: $3FFE/$3FFF 書き込みが $2006/$2007 経由で読み戻せる`` () =
    let state =
        mkState [||]
        |> fun s -> Bus.write s 0x3FFEus 0x21uy // reg6(=$2006) hi
        |> fun s -> Bus.write s 0x3FFEus 0x00uy // reg6 lo → V=$2100
        |> fun s -> Bus.write s 0x3FFFus 0x5Auy // reg7(=$2007) VRAM[$2100]=0x5A
        |> fun s -> Bus.write s 0x2006us 0x21uy
        |> fun s -> Bus.write s 0x2006us 0x00uy

    let state', _ = Bus.read state 0x2007us // buffered read の空読み
    Bus.read state' 0x0000us |> ignore // 続けて読むと 2 回目は PPU が無視するので 1 サイクル空ける
    let _, data = Bus.read state' 0x2007us
    data |> should equal 0x5Auy

[<Fact>]
let ``BusState の PPU レジスタミラー: $200A 読み出しは $2002 と同様に VBlank をクリアする`` () =
    let state =
        { mkState [||] with
            PpuLive =
                { (mkState [||]).Ppu with
                    Status = PpuState.VBlankFlag } }

    let state', _ = Bus.read state 0x200Aus
    state'.Ppu.Status &&& PpuState.VBlankFlag |> should equal 0uy

[<Fact>]
let ``2 つの Bus は独立した Apu.PcmBuffer を持つ（音声メモリを共有しない）`` () =
    let busA = mkMmc3State ()
    let busB = mkMmc3State ()
    busA.Apu.PcmBuffer.[0] <- 12345s
    busB.Apu.PcmBuffer.[0] |> should equal 0s
