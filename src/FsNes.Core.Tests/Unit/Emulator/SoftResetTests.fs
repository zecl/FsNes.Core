module FsNes.Core.Tests.Unit.Emulator.SoftResetTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Apu
open FsNes.Core.Cpu
open FsNes.Core.Emulator
open FsNes.Core.Ppu

// RESET ボタンで残る値と戻る値を見る。電源の入れ直し（ROM の読み直し）は全部を戻すので、代わりにならない。
// 出典: NESdev「CPU power up state」「PPU power up state」の After reset の列

[<Fact>]
let ``soft reset は PPU の $2000/$2001/write ラッチ/read バッファをクリアする`` () =
    let ppu =
        { PpuState.create () with
            Ctrl = 0x1Cuy
            Mask = 0x1Euy
            W = true
            ReadBuf = 0x5Auy }

    let r = PpuState.softReset ppu

    r.Ctrl |> should equal 0uy
    r.Mask |> should equal 0uy
    r.W |> should equal false
    r.ReadBuf |> should equal 0uy

[<Fact>]
let ``soft reset は PPU の $2002/OAMADDR/VRAM アドレスを保持する（power cycle との差）`` () =
    let ppu =
        { PpuState.create () with
            Status = 0x80uy
            OamAddr = 0x30uy
            V = 0x2345us }

    let r = PpuState.softReset ppu

    r.Status |> should equal 0x80uy
    r.OamAddr |> should equal 0x30uy
    r.V |> should equal 0x2345us

[<Fact>]
let ``soft reset は odd frame を no にしつつ FrameCount の単調性を捨てない`` () =
    // 出典: NESdev PPU power up state。リセット後は odd frame でない。
    // odd frame は FrameCount の bit0。0 に戻すと累計のフレーム数が失われるので、奇数のとき 1 引く
    let ppu =
        { PpuState.create () with
            FrameCount = 7UL }

    let r = PpuState.softReset ppu

    (r.FrameCount &&& 1UL) |> should equal 0UL
    r.FrameCount |> should equal 6UL

/// 5 ステップモードで、pulse1 が鳴っている APU
let private busyApu () : ApuState =
    Apu.initial ()
    |> fun s -> Apu.writeRegister s 0x4017us 0x80uy // 5 ステップモード
    |> fun s -> Apu.writeRegister s 0x4015us 0x0Fuy // 全 ch enable
    |> fun s -> Apu.writeRegister s 0x4000us 0x08uy // pulse1 定音量
    |> fun s -> Apu.writeRegister s 0x4003us 0x08uy // pulse1 長さカウンタロード

[<Fact>]
let ``soft reset は APU を silence する（$4015=0 相当・長さカウンタが 0）`` () =
    let apu = busyApu ()
    // 前提: リセットの前は鳴っている
    apu.Pulse1.LengthCounter |> should greaterThan 0

    let r = Apu.softReset apu

    r.Pulse1.LengthCounter |> should equal 0
    r.Pulse2.LengthCounter |> should equal 0
    r.Triangle.LengthCounter |> should equal 0
    r.Noise.LengthCounter |> should equal 0

[<Fact>]
let ``soft reset は APU の $4017 モードを保持する（power cycle との差）`` () =
    let apu = busyApu ()
    apu.FrameCounter.Mode5Step |> should equal true

    let r = Apu.softReset apu

    r.FrameCounter.Mode5Step |> should equal true

[<Fact>]
let ``soft reset は $4017 を最後に書かれた値で書き直し、その実効化は RESET 開始前に完了する`` () =
    // 出典: blargg apu_reset 4017_written。リセットで、最後に $4017 へ書いた値が書き直される。
    // 同 4017_timing（合格は 6〜12 クロック）。書き直し → 遅延（RESET の 7 サイクル）→ 実行の順で、ResetDelay を残すと 4 クロックになって外れる
    let settled =
        let a = busyApu ()

        { a with
            FrameCounter =
                { a.FrameCounter with
                    ResetDelay = 0
                    Cycle = 12345 } }

    let r = Apu.softReset settled

    r.FrameCounter.ResetDelay |> should equal 0
    r.FrameCounter.Cycle |> should equal 0
    r.FrameCounter.Mode5Step |> should equal true

[<Fact>]
let ``soft reset は APU のフレーム IRQ をクリアする`` () =
    // 出典: blargg apu_reset irq_flag_cleared。電源投入とリセットで IRQ のフラグは消える
    let apu =
        { busyApu () with
            FrameIrq = true
            FrameIrqClear = true }

    let r = Apu.softReset apu

    r.FrameIrq |> should equal false
    r.FrameIrqClear |> should equal false

[<Theory>]
[<InlineData(0x55)>]
[<InlineData(-1)>]
let ``soft reset で音を止めても、DMC の DMA は残らない`` (buffer: int) =
    let a = busyApu ()

    let apu =
        { a with
            Dmc =
                { a.Dmc with
                    SampleBuffer = buffer
                    BytesRemaining = 5
                    DmaDelay = 0 } }

    let r = Apu.softReset apu

    r.Dmc.StopPlan |> should equal 0
    Apu.dmcNeedsByte r |> should equal false
    Apu.dmcAborts r |> should equal false

[<Fact>]
let ``soft reset は triangle の位相を 0 に戻す（出力 15）`` () =
    // 出典: NESdev の APU の表の After reset。$4015=0 は長さカウンタを 0 にするだけなので、位相は別に戻す
    let apu =
        let a = busyApu ()

        { a with
            Triangle = { a.Triangle with SequenceStep = 17 } }

    let r = Apu.softReset apu

    r.Triangle.SequenceStep |> should equal 0

[<Fact>]
let ``soft reset は DMC の DAC 出力を bit0 だけ残す（$4011 &= 1）`` () =
    let apu =
        { busyApu () with
            Dmc =
                { (busyApu ()).Dmc with
                    OutputLevel = 0x7Fuy |> int } }

    let r = Apu.softReset apu

    r.Dmc.OutputLevel |> should equal 1

/// NROM の合成 iNES。reset ベクタ→$C000。APU を鳴らし RAM/X/Y に値を置いてから自己ループ。
let private mkSoftResetRom () : byte[] =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy // "NES\x1A"
    header.[4] <- 1uy // PRG 1×16KB
    header.[5] <- 1uy // CHR 1×8KB

    let prg = Array.zeroCreate<byte> 16384

    // NROM 16KB は $8000/$C000 の両方へミラー。PRG offset 0 = $C000。
    let code =
        [| 0xA9uy
           0x0Fuy // LDA #$0F
           0x8Duy
           0x15uy
           0x40uy // STA $4015   ; 全 ch enable
           0xA9uy
           0x08uy // LDA #$08
           0x8Duy
           0x00uy
           0x40uy // STA $4000   ; pulse1 定音量
           0xA9uy
           0xFFuy // LDA #$FF
           0x8Duy
           0x02uy
           0x40uy // STA $4002   ; timer low
           0xA9uy
           0x08uy // LDA #$08
           0x8Duy
           0x03uy
           0x40uy // STA $4003   ; pulse1 長さカウンタロード
           0xA9uy
           0x42uy // LDA #$42
           0x8Duy
           0x00uy
           0x03uy // STA $0300   ; RAM へマーカー
           0xA2uy
           0x11uy // LDX #$11
           0xA0uy
           0x22uy // LDY #$22
           0x4Cuy
           0x1Duy
           0xC0uy |] // JMP $C01D ; 自己ループ

    System.Array.Copy(code, 0, prg, 0, code.Length)
    // NMI と IRQ は自己ループへ。reset ベクタは $C000
    prg.[0x3FFA] <- 0x1Duy
    prg.[0x3FFB] <- 0xC0uy
    prg.[0x3FFC] <- 0x00uy
    prg.[0x3FFD] <- 0xC0uy
    prg.[0x3FFE] <- 0x1Duy
    prg.[0x3FFF] <- 0xC0uy

    Array.concat [ header; prg; Array.zeroCreate 8192 ]

let private loadAndRun () =
    let emu =
        match NesEmulator.LoadRomBytes(mkSoftResetRom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    (emu :> IEmulator).RunFrame()
    emu

[<Fact>]
let ``soft reset は RAM と A/X/Y を保持する（power cycle との差）`` () =
    let emu = loadAndRun ()
    // 前提: PRG コードが RAM とレジスタに値を置いた。
    NesMachine.peek emu.Machine 0x0300us |> should equal 0x42uy

    let m = NesMachine.softReset emu.Machine

    NesMachine.peek m 0x0300us |> should equal 0x42uy
    (NesMachine.cpu m).A |> should equal 0x42uy
    (NesMachine.cpu m).X |> should equal 0x11uy
    (NesMachine.cpu m).Y |> should equal 0x22uy

[<Fact>]
let ``soft reset は SP を 3 減算し I をセットし PC を reset ベクタへ載せる`` () =
    let emu = loadAndRun ()
    let before = NesMachine.cpu emu.Machine
    // Cpu はその場で書き換わるので、減算前の SP を値で残す
    let sp0 = before.SP

    let m = NesMachine.softReset emu.Machine
    let after = NesMachine.cpu m

    // 出典: NESdev CPU power up state の After reset。S は 3 減り、I は 1、PC は $FFFC の値
    after.SP |> should equal (sp0 - 3uy)
    StatusFlags.isSet after.P StatusFlags.I |> should equal true
    after.PC |> should equal 0xC000us

[<Fact>]
let ``soft reset は APU を silence する（統合・$4015 が 0 を返す）`` () =
    let emu = loadAndRun ()
    // 前提: リセット前は pulse1 の長さカウンタが生きている（$4015 bit0=1）。
    NesMachine.read emu.Machine 0x4015us &&& 0x01uy |> should equal 0x01uy

    let m = NesMachine.softReset emu.Machine

    NesMachine.read m 0x4015us |> should equal 0uy

[<Fact>]
let ``ISoftReset は RAM を保持したままリセットする（フロント窓口）`` () =
    let emu = loadAndRun ()
    // 前提: PRG コードが RAM にマーカーを書いた。
    NesMachine.peek emu.Machine 0x0300us |> should equal 0x42uy

    (emu :> ISoftReset).SoftReset()

    NesMachine.peek emu.Machine 0x0300us |> should equal 0x42uy
    (NesMachine.cpu emu.Machine).PC |> should equal 0xC000us

[<Fact>]
let ``power cycle（ROM 再ロード）は RAM を失う（ISoftReset との対比）`` () =
    let emu = loadAndRun ()
    NesMachine.peek emu.Machine 0x0300us |> should equal 0x42uy

    let reloaded =
        match NesEmulator.LoadRomBytes(mkSoftResetRom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    NesMachine.peek reloaded.Machine 0x0300us |> should equal 0uy
