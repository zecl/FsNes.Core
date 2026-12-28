module FsNes.Core.Tests.Unit.Ppu.PpuMemoryTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

[<Fact>]
let ``Horizontal mirror: NT0 と NT1 は同じ 1KB にマップされる`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x2000us, 0xAAuy) // NT0 先頭
    mem.Read(0x2400us) |> should equal 0xAAuy // NT1 = NT0 のミラー

[<Fact>]
let ``Horizontal mirror: NT2 と NT3 は同じ 1KB にマップされる`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x2800us, 0xBBuy) // NT2 先頭
    mem.Read(0x2C00us) |> should equal 0xBBuy // NT3 = NT2 のミラー

[<Fact>]
let ``Horizontal mirror: NT0 と NT2 は独立している`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x2000us, 0x11uy)
    mem.Write(0x2800us, 0x22uy)
    mem.Read(0x2000us) |> should equal 0x11uy
    mem.Read(0x2800us) |> should equal 0x22uy

[<Fact>]
let ``Vertical mirror: NT0 と NT2 は同じ 1KB にマップされる`` () =
    let mem = PpuMemory(Vertical)
    mem.Write(0x2000us, 0xCCuy) // NT0 先頭
    mem.Read(0x2800us) |> should equal 0xCCuy // NT2 = NT0 のミラー

[<Fact>]
let ``Vertical mirror: NT1 と NT3 は同じ 1KB にマップされる`` () =
    let mem = PpuMemory(Vertical)
    mem.Write(0x2400us, 0xDDuy) // NT1 先頭
    mem.Read(0x2C00us) |> should equal 0xDDuy // NT3 = NT1 のミラー

[<Fact>]
let ``Vertical mirror: NT0 と NT1 は独立している`` () =
    let mem = PpuMemory(Vertical)
    mem.Write(0x2000us, 0x33uy)
    mem.Write(0x2400us, 0x44uy)
    mem.Read(0x2000us) |> should equal 0x33uy
    mem.Read(0x2400us) |> should equal 0x44uy

[<Fact>]
let ``SingleScreenLower: 全 NT が最初の 1KB にマップされる`` () =
    let mem = PpuMemory(SingleScreenLower)
    mem.Write(0x2400us, 0x55uy) // NT1 に書いても…
    mem.Read(0x2000us) |> should equal 0x55uy // …NT0 と同じ先頭 1KB
    mem.Read(0x2C00us) |> should equal 0x55uy // NT3 も同じ

[<Fact>]
let ``SingleScreenUpper: 全 NT が 2 番目の 1KB にマップされる`` () =
    let mem = PpuMemory(SingleScreenUpper)
    mem.Write(0x2000us, 0x66uy)
    mem.Read(0x2800us) |> should equal 0x66uy
    // 下の 1KB とは別
    let lower = PpuMemory(SingleScreenLower)
    lower.Write(0x2000us, 0x77uy)
    lower.Read(0x2400us) |> should equal 0x77uy

[<Fact>]
let ``SetMirror は mirroring を動的に変更する`` () =
    let mem = PpuMemory(Vertical)
    // Vertical では NT0 と NT1 は別
    mem.Write(0x2000us, 0x01uy)
    mem.Write(0x2400us, 0x02uy)
    mem.Read(0x2000us) |> should equal 0x01uy
    // Horizontal では NT0 と NT1 が同じ 1KB
    mem.SetMirror(Horizontal)
    mem.Write(0x2000us, 0xABuy)
    mem.Read(0x2400us) |> should equal 0xABuy

[<Fact>]
let ``Palette の書き込みと読み出しがラウンドトリップする`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F01us, 0x0Fuy)
    mem.Read(0x3F01us) |> should equal 0x0Fuy

[<Fact>]
let ``Palette mirrors: $3F10 は $3F00 をミラーする（sprite 0 = BG 0）`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F00us, 0x1Duy)
    mem.Read(0x3F10us) |> should equal 0x1Duy

[<Fact>]
let ``Palette mirrors: $3F14 は $3F04 をミラーする`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F04us, 0x2Auy)
    mem.Read(0x3F14us) |> should equal 0x2Auy

[<Fact>]
let ``Palette mirrors: $3F18 は $3F08 をミラーする`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F08us, 0x3Buy)
    mem.Read(0x3F18us) |> should equal 0x3Buy

[<Fact>]
let ``Palette mirrors: $3F1C は $3F0C をミラーする`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F0Cus, 0x0Euy)
    mem.Read(0x3F1Cus) |> should equal 0x0Euy

[<Fact>]
let ``Palette mirrors は双方向: $3F10 に書き込み $3F00 を読む`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F10us, 0x25uy)
    mem.Read(0x3F00us) |> should equal 0x25uy

[<Fact>]
let ``Palette high range mirrors: $3F20 は $3F00 をミラーする`` () =
    // $3F20-$3FFF は 32 バイトごとの繰り返し
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F00us, 0x17uy)
    mem.Read(0x3F20us) |> should equal 0x17uy

[<Fact>]
let ``Palette high range mirrors: $3FFF は $3F1F をミラーする`` () =
    // 0x3FFF & 0x1F = 0x1F
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F1Fus, 0x29uy)
    mem.Read(0x3FFFus) |> should equal 0x29uy

[<Fact>]
let ``Palette: $3F00 と $3F04 は独立している（誤ったミラーなし）`` () =
    let mem = PpuMemory(Horizontal)
    mem.Write(0x3F00us, 0x01uy)
    mem.Write(0x3F04us, 0x02uy)
    mem.Read(0x3F00us) |> should equal 0x01uy
    mem.Read(0x3F04us) |> should equal 0x02uy

let private fillBgColorsByLoop (mem: PpuMemory) (dst: uint32[]) (colors: uint32[]) =
    for i in 0..31 do
        dst.[i] <- colors.[int (mem.Read(0x3F00us + uint16 i)) &&& 0x3F]

[<Fact>]
let ``FillBgColors は 64 色に満たない colors でも、引く番号の範囲なら描ける`` () =
    let mem = PpuMemory(Horizontal)
    let dst = Array.zeroCreate<uint32> 32
    mem.LoadPalette(Array.zeroCreate 32)
    mem.FillBgColors(dst, [| 0xFF112233u |])
    dst |> should equal (Array.create 32 0xFF112233u)

[<Fact>]
let ``FillBgColors は dst と colors が同じ配列でも 1 色ずつ順に書き換える`` () =
    let mem = PpuMemory(Horizontal)

    for i in 0..31 do
        mem.Write(0x3F00us + uint16 i, byte ((i * 7 + 3) &&& 0x3F))

    let shared = Array.init 64 (fun i -> 0xFF000000u ||| uint32 (i * 0x010203))
    let expected = Array.copy shared
    fillBgColorsByLoop mem expected expected
    mem.FillBgColors(shared, shared)
    shared |> should equal expected

[<Fact>]
let ``FillBgColors は続けて呼んでも、その時点のパレットと色の表で描く`` () =
    let mem = PpuMemory(Horizontal)
    let dst = Array.zeroCreate<uint32> 32
    let expected = Array.zeroCreate<uint32> 32

    let check (step: string) (colors: uint32[]) =
        fillBgColorsByLoop mem expected colors
        mem.FillBgColors(dst, colors)

        if dst <> expected then
            failwithf "%s: expected %A, actual %A" step expected dst

    let colors = Array.init 64 (fun i -> 0xFF000000u ||| uint32 (i * 0x010203 + 1))
    check "はじめ" colors

    for i in 0..31 do
        mem.Write(0x3F00us + uint16 i, byte ((i * 7 + 3) &&& 0x3F))
        check $"$3F%02X{i} に書いた" colors

    for i in 0..31 do
        mem.PaletteRam.[i] <- byte ((i * 5 + 1) &&& 0x3F)
        check $"PaletteRam.[{i}] を直に書いた" colors

    for i in 0..63 do
        colors.[i] <- colors.[i] ^^^ 0x00FFFFFFu
        check $"色の表の {i} 番を直に書いた" colors

    check "別の色の表" (Array.init 64 (fun i -> 0xFF000000u ||| uint32 (i * 0x030201 + 7)))
    check "元の色の表" colors
    mem.LoadPalette(Array.init 32 (fun i -> byte ((i * 11 + 2) &&& 0x3F)))
    check "LoadPalette" colors
    Array.fill dst 0 32 0u
    check "書き先を消した" colors
    mem.FillBgColors(Array.zeroCreate 32, colors)
    check "別の書き先のあと" colors
