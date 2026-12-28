module FsNes.Core.Tests.Unit.Emulator.Fme7BootSmokeTests

open System.Text
open System.Text.Json.Nodes
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Mapper
open FsNes.Core.Emulator

// 合成カートで、落ちずにフレームが回ることだけを見る。画が正しいかは見ない

/// mapper 69 の合成 iNES。PRG は 16KB（2×8KB）、reset ベクタは $E000。
/// バンク（$8000/$A000）と $6000 の work RAM を触ってから自己ループ
let private mkFme7Rom () : byte[] =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy // "NES\x1A"
    header.[4] <- 1uy // PRG 1×16KB
    header.[5] <- 1uy // CHR 1×8KB
    header.[6] <- byte ((69 &&& 0x0F) <<< 4) // mapper 下位 nibble
    header.[7] <- byte (69 &&& 0xF0) // mapper 上位 nibble

    let prg = Array.zeroCreate<byte> 16384

    // 最終バンク（bank1）が $E000-$FFFF に固定で来る。PRG の 0x2000-0x3FFF にコードを置く
    let code =
        [| 0xA9uy
           0x09uy // LDA #$09        ; command 9（PRG bank $8000）
           0x8Duy
           0x00uy
           0x80uy // STA $8000 ; command latch
           0xA9uy
           0x01uy // LDA #$01
           0x8Duy
           0x00uy
           0xA0uy // STA $A000 ; Prg[0]=1（$8000 に bank1）
           0xA9uy
           0x08uy // LDA #$08        ; command 8（$6000 制御）
           0x8Duy
           0x00uy
           0x80uy // STA $8000 ; command latch
           0xA9uy
           0xC0uy // LDA #$C0        ; bit6 RAM + bit7 enable
           0x8Duy
           0x00uy
           0xA0uy // STA $A000 ; $6000 を work RAM(RW) 化
           0xA9uy
           0x42uy // LDA #$42
           0x8Duy
           0x00uy
           0x60uy // STA $6000 ; work RAM へ書込（RAM&enable ゆえ通る）
           0xADuy
           0x00uy
           0x60uy // LDA $6000 ; 読み戻し（sunsoftRead6000 経路）
           0x4Cuy
           0x1Cuy
           0xE0uy |] // JMP $E01C ; self-loop（フレーム境界まで回す）

    System.Array.Copy(code, 0, prg, 0x2000, code.Length)
    // reset ベクタは $E000。NMI と IRQ はループの先へ
    prg.[0x3FFA] <- 0x1Cuy
    prg.[0x3FFB] <- 0xE0uy
    prg.[0x3FFC] <- 0x00uy
    prg.[0x3FFD] <- 0xE0uy
    prg.[0x3FFE] <- 0x1Cuy
    prg.[0x3FFF] <- 0xE0uy

    Array.concat [ header; prg; Array.zeroCreate 8192 ]

[<Fact>]
let ``FME-7(69) は LoadRomBytes→RunFrame×30 が throw しない（統合 boot smoke）`` () =
    let emu =
        match NesEmulator.LoadRomBytes(mkFme7Rom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    let e = emu :> IEmulator

    for _ in 1..30 do
        e.RunFrame()

    e.FrameBuffer.Length |> should equal (256 * 240)

[<Fact>]
let ``FME-7(69) work RAM($6000)は RAM&enable 化後に PRG コードが書いた値を保持する`` () =
    let emu =
        match NesEmulator.LoadRomBytes(mkFme7Rom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    (emu :> IEmulator).RunFrame() // PRG コードが $6000 を RAM 化して 0x42 を書く

    (NesMachine.cartridge emu.Machine).PrgRam.[0] |> should equal 0x42uy

/// $C000/$E000 で 5B 音源を叩く mapper 69 の合成 iNES。R7 は tone A だけ enable（active low）、R8 は音量 15。
/// period を最大の 0xFFFF にして、1 フレームの間 tone A を high のままにする
let private mkFme75BRom () : byte[] =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy // "NES\x1A"
    header.[4] <- 1uy // PRG 1×16KB
    header.[5] <- 1uy // CHR 1×8KB
    header.[6] <- byte ((69 &&& 0x0F) <<< 4)
    header.[7] <- byte (69 &&& 0xF0)

    let prg = Array.zeroCreate<byte> 16384

    // $C000 でレジスタを選び、$E000 で値を書く
    let code =
        [| 0xA9uy
           0x07uy
           0x8Duy
           0x00uy
           0xC0uy // LDA #$07 / STA $C000 ; select R7
           0xA9uy
           0x3Euy
           0x8Duy
           0x00uy
           0xE0uy // LDA #$3E / STA $E000 ; mixer=tone A のみ enable
           0xA9uy
           0x08uy
           0x8Duy
           0x00uy
           0xC0uy // LDA #$08 / STA $C000 ; select R8
           0xA9uy
           0x0Fuy
           0x8Duy
           0x00uy
           0xE0uy // LDA #$0F / STA $E000 ; ch A volume=15
           0xA9uy
           0x01uy
           0x8Duy
           0x00uy
           0xC0uy // LDA #$01 / STA $C000 ; select R1
           0xA9uy
           0xFFuy
           0x8Duy
           0x00uy
           0xE0uy // LDA #$FF / STA $E000 ; period hi
           0xA9uy
           0x00uy
           0x8Duy
           0x00uy
           0xC0uy // LDA #$00 / STA $C000 ; select R0
           0xA9uy
           0xFFuy
           0x8Duy
           0x00uy
           0xE0uy // LDA #$FF / STA $E000 ; period lo → period=0xFFFF
           0x4Cuy
           0x28uy
           0xE0uy |] // JMP $E028 ; self-loop（コード長 40 → $E028）

    System.Array.Copy(code, 0, prg, 0x2000, code.Length)
    prg.[0x3FFA] <- 0x28uy
    prg.[0x3FFB] <- 0xE0uy
    prg.[0x3FFC] <- 0x00uy
    prg.[0x3FFD] <- 0xE0uy
    prg.[0x3FFE] <- 0x28uy
    prg.[0x3FFF] <- 0xE0uy

    Array.concat [ header; prg; Array.zeroCreate 8192 ]

[<Fact>]
let ``FME-7(69) 5B 音源は $C000/$E000 write が Bus 経由で島に届き per-cycle tick で非ゼロ level を出す`` () =
    let emu =
        match NesEmulator.LoadRomBytes(mkFme75BRom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    (emu :> IEmulator).RunFrame()

    // tone A は high のままなので、Level は音量 15 の表の値 volumeLut[15] = 177
    match NesMachine.mapper emu.Machine with
    | Sunsoft(_, _, audio) ->
        let snap = audio.FullSnapshot()
        snap.Registers.[7] |> should equal 0x3Euy
        snap.Registers.[8] |> should equal 0x0Fuy
        audio.Level |> should equal 177
    | other -> failwithf "expected Sunsoft, got %A" other

[<Fact>]
let ``5B のセーブは音源が進み始めると版が 28 になり、欄の無いセーブも読める`` () =
    let load () =
        match NesEmulator.LoadRomBytes(mkFme75BRom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    let emu = load ()
    (SaveState.toDto emu.Machine).FormatVersion |> should equal 24
    (SaveState.toDto emu.Machine).Sunsoft5BWave |> should equal Array.empty<int>
    (emu :> IEmulator).RunFrame()
    (SaveState.toDto emu.Machine).FormatVersion |> should equal 28

    for reg, value in [ 7, 0x37; 6, 3; 8, 0x10; 11, 9; 13, 0xE ] do
        NesMachine.write emu.Machine 0xC000us (byte reg)
        NesMachine.write emu.Machine 0xE000us (byte value)

    (emu :> IEmulator).RunFrame()
    let used = SaveState.toDto emu.Machine
    used.FormatVersion |> should equal 28
    used.Sunsoft5BWave.Length |> should equal 4

    let saved = (emu :> ISaveState).SaveState()
    let other = load ()
    (other :> ISaveState).LoadState saved
    (SaveState.toDto other.Machine).Sunsoft5BWave |> should equal used.Sunsoft5BWave

    (emu :> IEmulator).DrainAudio() |> ignore
    (other :> IEmulator).DrainAudio() |> ignore

    for _ in 1..20 do
        (emu :> IEmulator).RunFrame()
        (other :> IEmulator).RunFrame()
        let sound = (emu :> IEmulator).DrainAudio()
        (Array.distinct sound).Length |> should be (greaterThan 10)
        (other :> IEmulator).DrainAudio() |> should equal sound

    let old = (nonNull (JsonNode.Parse(Encoding.UTF8.GetString saved))).AsObject()
    old.Remove "Sunsoft5BWave" |> should equal true
    old.["FormatVersion"] <- JsonValue.Create 24
    (other :> ISaveState).LoadState(Encoding.UTF8.GetBytes(old.ToJsonString()))
    (SaveState.toDto other.Machine).Sunsoft5BWave |> should equal Array.empty<int>
