module FsNes.Core.Tests.Unit.Apu.AudioStemsTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Apu

let private write (addr: uint16) (v: byte) (s: ApuState) = Apu.writeRegister s addr v

// 矩形波 1 本と三角波を鳴らす。音量は定数 15、長さは長くとる
let private playing (pulse: bool) (triangle: bool) : ApuState =
    let s = Apu.initial ()

    let s =
        s
        |> write 0x4015us ((if pulse then 0x01uy else 0uy) ||| (if triangle then 0x04uy else 0uy))
        |> write 0x4000us 0xBFuy
        |> write 0x4002us 0x80uy
        |> write 0x4003us 0x08uy
        |> write 0x4008us 0xFFuy
        |> write 0x400Aus 0x40uy
        |> write 0x400Bus 0x08uy

    s

let private run (s: ApuState) = Apu.tickCycles s 30000

[<Fact>]
let ``切っているあいだは ch ごとの音を返さず、置き場も確保しない`` () =
    let _, mono, stems = Apu.drainPcmWithStems (run (playing true true))
    mono.Length |> should be (greaterThan 0)
    stems |> should be Empty
    (Apu.initial ()).StemBuffer |> should be Empty

[<Fact>]
let ``入れても mono の出力は 1 bit も変わらない`` () =
    let _, plain = Apu.drainPcm (run (playing true true))
    let _, mono, _ = Apu.drainPcmWithStems (run (Apu.setStems true (playing true true)))
    mono |> should equal plain

[<Fact>]
let ``1 サンプルに 5 個ずつ並び、1 本だけ鳴っているときはその ch が mono と同じ値になる`` () =
    let _, mono, stems =
        Apu.drainPcmWithStems (run (Apu.setStems true (playing false true)))

    stems.Length |> should equal (mono.Length * Apu.StemCount)

    for i in 0 .. mono.Length - 1 do
        stems.[i * Apu.StemCount + 2] |> should equal mono.[i]

        for ch in [ 0; 1; 3; 4 ] do
            stems.[i * Apu.StemCount + ch] |> should equal 0s

    mono |> Array.exists (fun v -> v <> 0s) |> should equal true

[<Fact>]
let ``矩形波 1 だけ鳴っているときは、矩形波 2 の ch は 0 のまま`` () =
    let _, mono, stems =
        Apu.drainPcmWithStems (run (Apu.setStems true (playing true false)))

    // 三角波は止めても最後の段の値を出し続けるので、mono とは比べない
    for i in 0 .. mono.Length - 1 do
        stems.[i * Apu.StemCount + 1] |> should equal 0s

    Array.init mono.Length (fun i -> stems.[i * Apu.StemCount])
    |> Array.exists (fun v -> v <> 0s)
    |> should equal true

[<Fact>]
let ``2 本鳴っているときは、それぞれの ch に分かれる`` () =
    let _, mono, stems =
        Apu.drainPcmWithStems (run (Apu.setStems true (playing true true)))

    let at ch =
        Array.init mono.Length (fun i -> stems.[i * Apu.StemCount + ch])

    at 0 |> Array.exists (fun v -> v <> 0s) |> should equal true
    at 2 |> Array.exists (fun v -> v <> 0s) |> should equal true

[<Fact>]
let ``ミュートした ch の音は 0 になる`` () =
    let s = Apu.setStems true (playing true true)

    s.AudibleMask <-
        { AudibleMask.allOn with
            Triangle = false }

    let _, _, stems = Apu.drainPcmWithStems (run s)

    Array.init (stems.Length / Apu.StemCount) (fun i -> stems.[i * Apu.StemCount + 2])
    |> Array.forall (fun v -> v = 0s)
    |> should equal true

[<Fact>]
let ``取り出したあとの未読は 0 になり、続けて取り出すと新しい分だけが来る`` () =
    let s, _, _ = Apu.drainPcmWithStems (run (Apu.setStems true (playing true true)))
    s.PcmCount |> should equal 0
    let _, mono, stems = Apu.drainPcmWithStems (Apu.tickCycles s 4000)
    stems.Length |> should equal (mono.Length * Apu.StemCount)

[<Theory>]
[<InlineData(10)>]
[<InlineData(300)>]
let ``切って入れ直しても、前の分が ch ごとの音に混ざらない`` (off: int) =
    let held = Apu.initial () |> write 0x4011us 0x7Fuy
    let s = Apu.tickCycles (Apu.setStems true held) 30
    let s = Apu.tickCycles (Apu.setStems false s) off
    let _, _, _ = Apu.drainPcmWithStems s
    let _, _, stems = Apu.drainPcmWithStems (Apu.tickCycles (Apu.setStems true s) 400)
    let level = int16 (Mixer.mix 0 0 0 0 127 * 32767.0)

    let dmc =
        Array.init (stems.Length / Apu.StemCount) (fun i -> stems.[i * Apu.StemCount + 4])

    dmc.Length |> should be (greaterThan 5)
    dmc |> Array.filter (fun v -> v > level + 1s) |> should be Empty

    dmc
    |> Array.skip 1
    |> Array.filter (fun v -> abs (int v - int level) > 1)
    |> should be Empty
