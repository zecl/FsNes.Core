module FsNes.Core.Tests.Unit.Mapper.Fme7Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Sunsoft FME-7（mapper 69）。$8000 でコマンドを選び、$A000 で値を書く。出典: NESdev INES_Mapper_069

/// PRG 256KB・CHR 128KB・PrgRam 8KB。各 8KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x2000)

    for b in 0..31 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (128 * 0x400)

    for b in 0..127 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 69
          PrgBanks = 16 // 16×16KB=256KB
          ChrBanks = 16 // 16×8KB=128KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 8192 }

/// command を latch（$8000）してから param（$A000）を書く。
let private cmd st (command: int) (value: int) =
    let st1 = Fme7.write st 0x8000us (byte command)
    Fme7.write st1 0xA000us (byte value)

[<Fact>]
let ``PRG: cmd$9/$A/$B が $8000/$A000/$C000 の 8KB 可変・$E000 は固定最終`` () =
    let cart = mkCart ()

    let s =
        Fme7.initial
        |> fun st -> cmd st 0x9 5 // $8000-$9FFF = bank5
        |> fun st -> cmd st 0xA 6 // $A000-$BFFF = bank6
        |> fun st -> cmd st 0xB 7 // $C000-$DFFF = bank7

    Fme7.cpuRead s cart 0x8000us |> should equal 5uy
    Fme7.cpuRead s cart 0xA000us |> should equal 6uy
    Fme7.cpuRead s cart 0xC000us |> should equal 7uy
    Fme7.cpuRead s cart 0xE000us |> should equal 31uy // 固定 最終 bank31

[<Fact>]
let ``PRG: cmd$9-B は下位6bit のみ採用（bit6/7 マスク）`` () =
    let cart = mkCart ()
    let s = cmd Fme7.initial 0x9 0xC5 // 0xC5 & 0x3F = 5
    Fme7.cpuRead s cart 0x8000us |> should equal 5uy

[<Fact>]
let ``CHR: cmd$0-7 が 8 スロットを個別選択（value=1KB バンク番号）`` () =
    let cart = mkCart ()
    let mutable s = Fme7.initial

    for slot in 0..7 do
        s <- cmd s slot (slot * 5) // 0,5,10,...35

    let offs = Fme7.chrBankOffsets s cart

    for slot in 0..7 do
        offs.[slot] |> should equal ((slot * 5) * 0x400)

[<Fact>]
let ``mirror: cmd$C 下位2bit → 0=V/1=H/2=1ScA/3=1ScB`` () =
    let m v =
        cmd Fme7.initial 0xC v |> Fme7.mirrorMode

    m 0 |> should equal Vertical
    m 1 |> should equal Horizontal
    m 2 |> should equal SingleScreenLower // ScreenA
    m 3 |> should equal SingleScreenUpper // ScreenB

[<Fact>]
let ``decode は addr&0xE000（$8ABC は $8000 と同じ command latch）`` () =
    let cart = mkCart ()

    let s =
        Fme7.write Fme7.initial 0x8ABCus 0x09uy // cmd9 latch
        |> fun st -> Fme7.write st 0xBFFFus 3uy // param → Prg[0]=3

    Fme7.cpuRead s cart 0x8000us |> should equal 3uy

[<Fact>]
let ``$C000/$E000（5B audio 帯）書込は banking を変えない`` () =
    let cart = mkCart ()

    let s =
        cmd Fme7.initial 0x9 5 // $8000=bank5
        |> fun st -> Fme7.write st 0xC000us 0xFFuy // audio select
        |> fun st -> Fme7.write st 0xE000us 0xFFuy // audio data

    Fme7.cpuRead s cart 0x8000us |> should equal 5uy // bank5 のまま

[<Fact>]
let ``$6000 (i) FME-7 以外(NROM/MMC3)では sunsoftRead6000 が ValueNone`` () =
    let cart = mkCart ()
    // ValueNone は FsUnit の should equal で比べられないので .IsNone で見る
    Mapper.sunsoftRead6000 Nrom cart 0x6000us
    |> ValueOption.isNone
    |> should equal true

    Mapper.sunsoftRead6000
        (Mmc3
            { BankSelect = 0uy
              Banks = Array.zeroCreate 8
              Mirror = Horizontal
              PrgRamProtect = 0uy })
        cart
        0x6000us
    |> ValueOption.isNone
    |> should equal true

[<Fact>]
let ``$6000 (ii) ROM モード（cmd$8 bit6=0）は $6000=PRG 8KB bank（bits5-0）`` () =
    let cart = mkCart ()
    // cmd$8 に 0x07（bit6=0=ROM モード・bank7）→ $6000 は PRG bank7 マーカー。
    let s = Sunsoft(cmd Fme7.initial 0x8 0x07, Fme7Irq(), Fme75BAudio())
    Mapper.sunsoftRead6000 s cart 0x6000us |> should equal (ValueSome 7uy)

[<Fact>]
let ``$6000 (iii) RAM enable（0xC0）は work RAM を read/write 往復`` () =
    let cart = mkCart ()
    cart.PrgRam.[0] <- 0x42uy // 事前に work RAM へ書いておく
    // cmd$8 に 0xC5（bit6=1 RAM・bit7=1 enable・bank5）→ $6000 は PrgRam を返す。
    let s = Sunsoft(cmd Fme7.initial 0x8 0xC5, Fme7Irq(), Fme75BAudio())
    Mapper.sunsoftRead6000 s cart 0x6000us |> should equal (ValueSome 0x42uy)

[<Fact>]
let ``$6000 (iv) RAM disable（0x40・bit7=0）は open bus（$FF）＝NoAccess`` () =
    let cart = mkCart ()
    cart.PrgRam.[0] <- 0x42uy // work RAM に値があっても disable なら見えない
    // cmd$8 に 0x40（bit6=1 RAM・bit7=0 disable）→ NoAccess=open bus。
    let s = Sunsoft(cmd Fme7.initial 0x8 0x40, Fme7Irq(), Fme75BAudio())
    Mapper.sunsoftRead6000 s cart 0x6000us |> should equal (ValueSome 0xFFuy)

[<Fact>]
let ``prgRamEnabled: RAM&enable のみ true（write 経路ゲート・ROM/disable は false）`` () =
    Mapper.prgRamEnabled (Sunsoft(cmd Fme7.initial 0x8 0xC5, Fme7Irq(), Fme75BAudio()))
    |> should equal true // RAM&enable

    Mapper.prgRamEnabled (Sunsoft(cmd Fme7.initial 0x8 0x40, Fme7Irq(), Fme75BAudio()))
    |> should equal false // RAM&disable

    Mapper.prgRamEnabled (Sunsoft(cmd Fme7.initial 0x8 0x05, Fme7Irq(), Fme75BAudio()))
    |> should equal false // ROM モード

[<Fact>]
let ``まとめて進めたときの音量は、5B の大きさになる`` () =
    let make () =
        let audio = Fme75BAudio()

        for reg, value in [ 7, 0x3Fuy; 8, 15uy ] do
            audio.Write(0xC000us, byte reg)
            audio.Write(0xE000us, value)

        Sunsoft(Fme7.initial, Fme7Irq(), audio)

    let cart = mkCart ()
    let one, many = make (), make ()
    Mapper.advanceExpansionAudio one 20
    let marks = [| 20 |]
    Mapper.advanceThroughSamples many cart 20 marks 0 1
    marks.[0] |> should equal (Mapper.expansionLevel one cart)
    marks.[0] |> should equal (177 * 204)
