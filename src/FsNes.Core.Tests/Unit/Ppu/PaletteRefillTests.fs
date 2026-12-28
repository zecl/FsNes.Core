module FsNes.Core.Tests.Unit.Ppu.PaletteRefillTests

open System.Collections.Generic
open Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Ppu

// 描画を切ったまま、行の途中で $2007 からパレットを書き換えて全部の色を並べる（blargg の full_nes_palette と同じ手順）。
// ROM は命令のサイクルを数えながら組み立て、画面の答えも同じサイクルの数から計算する。
// 出典: https://www.nesdev.org/wiki/PPU_palettes （Backdrop override）、https://www.nesdev.org/wiki/6502_cycle_times

type private Event =
    | Address of int
    | Data of byte
    | Emphasis of int

type private Assembler() =
    let code = List<byte>()
    let events = List<int * Event>()
    let mutable cycles = 0

    member _.Code = code.ToArray()
    member _.Events = events.ToArray()
    member _.Cycles = cycles
    member _.Here = 0x8000 + code.Count

    member _.Op(cost: int, [<System.ParamArray>] bytes: byte[]) =
        code.AddRange bytes
        cycles <- cycles + cost

    member _.Mark(event: Event) = events.Add(cycles, event)

    member _.Restart() =
        cycles <- 0
        events.Clear()

    /// target サイクル目まで待つ
    member this.WaitUntil(target: int) =
        while target - cycles > 20 do
            let loops = min 255 ((target - cycles - 3) / 5)
            this.Op(1 + 5 * loops, 0xA2uy, byte loops, 0xCAuy, 0xD0uy, 0xFDuy) // LDX #loops / DEX / BNE

        if (target - cycles) % 2 = 1 then
            this.Op(3, 0x24uy, 0x00uy) // BIT $00

        while cycles < target do
            this.Op(2, 0xEAuy) // NOP

[<Literal>]
let private Rows = 32

[<Literal>]
let private LinesPerRow = 4

/// NMI の処理の頭から、39 行目の右端の外までのドット数
[<Literal>]
let private ToTop = 20700

let private build () : byte[] * (int * Event)[] =
    let asm = Assembler()

    let store register =
        asm.Op(4, 0x8Euy, byte register, 0x20uy) // STX $20xx

    let loadX (value: int) = asm.Op(2, 0xA2uy, byte value)

    let waitVBlank () =
        asm.Op(4, 0x2Cuy, 0x02uy, 0x20uy) // BIT $2002
        asm.Op(2, 0x10uy, 0xFBuy) // BPL

    asm.Op(2, 0x78uy) // SEI
    asm.Op(2, 0xD8uy) // CLD
    loadX 0
    store 0x00
    store 0x01
    waitVBlank ()
    waitVBlank ()
    loadX 0x3F
    store 0x06
    loadX 0x0D
    store 0x06
    loadX 0x0F
    store 0x07
    loadX 0x80
    store 0x00
    let idle = asm.Here
    asm.Op(3, 0x4Cuy, byte idle, byte (idle >>> 8)) // JMP
    let nmi = asm.Here
    asm.Restart()

    for line in 0 .. Rows * LinesPerRow - 1 do
        asm.WaitUntil((ToTop + line * 341 + 2) / 3)
        let row = line / LinesPerRow
        let emphasis = row / 4
        loadX (emphasis <<< 5)
        store 0x01
        asm.Mark(Emphasis emphasis)
        loadX 0x3F
        store 0x06
        store 0x06
        asm.Mark(Address 0x3F3F)
        let first = row % 4 * 16
        loadX first

        for hue in 0..13 do
            if hue > 0 then
                asm.Op(2, 0xE8uy) // INX

            store 0x07
            asm.Mark(Data(byte (first + hue)))

    asm.Op(6, 0x40uy) // RTI

    let prg = Array.zeroCreate<byte> 0x4000
    Array.blit asm.Code 0 prg 0 asm.Code.Length

    Array.blit [| byte nmi; byte (nmi >>> 8); 0x00uy; 0x80uy; 0x00uy; 0x80uy |] 0 prg 0x3FFA 6

    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |] 0 header 0 6
    Array.concat [ header; prg; Array.zeroCreate 0x2000 ], asm.Events

/// NMI の処理が、VBlank の頭（241 行目の 1 ドット）から late ドット後に始まったときの画面
let private expected (events: (int * Event)[]) (late: int) : uint32[] =
    let colors = Palette.tinted false Palette.nesColors
    let palette = Array.zeroCreate<int> 32
    palette.[0x0D] <- 0x0F
    let mutable v = 0x3F0E
    let mutable emphasis = 0

    let entry address =
        let i = address &&& 0x1F
        if i &&& 0x13 = 0x10 then i - 0x10 else i

    let apply event =
        match event with
        | Address address -> v <- address
        | Data value ->
            palette.[entry v] <- int value
            v <- v + 1
        | Emphasis value -> emphasis <- value

    for _, event in events do
        apply event

    let screen = Array.zeroCreate<uint32> (256 * 240)
    let mutable next = 0

    for line in 0..239 do
        for x in 0..255 do
            let dot = (line + 21) * 341 + x - 1

            while next < events.Length && fst events.[next] * 3 + late <= dot do
                apply (snd events.[next])
                next <- next + 1

            screen.[line * 256 + x] <- colors.[emphasis * 64 + palette.[entry v]]

    screen

[<Fact>]
let ``描画を切って行の途中でパレットを書き換えると、448 通りの色と強調が計算どおりに並ぶ`` () =
    let rom, events = build ()

    let emu =
        match NesEmulator.LoadRomBytes rom with
        | Ok e -> e :> IEmulator
        | Error e -> failwith $"{e}"

    // NMI に入るまでの 7 サイクルと、JMP の途中で待つ分で、頭は 1 コマごとに数ドット散る
    let answers = [ for late in 18..42 -> late, expected events late ]

    for _ in 1..10 do
        emu.RunFrame()

    for frame in 1..8 do
        emu.RunFrame()

        let wrong =
            answers
            |> List.map (fun (late, answer) ->
                Array.fold2 (fun n a b -> if a = b then n else n + 1) 0 answer emu.FrameBuffer, late)
            |> List.min

        Assert.True(fst wrong = 0, $"{frame} コマ目: いちばん近い答え（{snd wrong} ドット後）でも {fst wrong} ドット違う")
