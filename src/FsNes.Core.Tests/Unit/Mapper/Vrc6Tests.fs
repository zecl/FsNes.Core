module FsNes.Core.Tests.Unit.Mapper.Vrc6Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Konami VRC6。VRC6a = mapper 24、VRC6b = mapper 26 で、レジスタを選ぶ A0 / A1 が入れ替わる

/// 各 8KB PRG バンク先頭に bank 番号、末尾(+0x1FFF)に bank+100 を書いた VRC6 カートリッジ。
let private mkCart (mapper: int) (prgBank8: int) =
    let prg = Array.zeroCreate<byte> (prgBank8 * 0x2000)

    for b in 0 .. prgBank8 - 1 do
        prg.[b * 0x2000] <- byte b
        prg.[b * 0x2000 + 0x1FFF] <- byte (b + 100)

    { Header =
        { Mapper = mapper
          PrgBanks = prgBank8 / 2
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (128 * 1024)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``variantFor6: 24=直接(A0/A1) / 26=スワップ`` () =
    let a = Vrc6.variantFor6 24
    Vrc.regIndex a 0xB003us |> should equal 3
    Vrc.regIndex a 0xB001us |> should equal 1
    let b = Vrc6.variantFor6 26
    Vrc.regIndex b 0xB001us |> should equal 2
    Vrc.regIndex b 0xB002us |> should equal 1

[<Fact>]
let ``VRC6 PRG: 16KB可変 $8000 / 8KB可変 $C000 / 8KB固定 $E000(最終)`` () =
    let cart = mkCart 24 16 // 16 バンク（128KB）
    let v = Vrc6.variantFor6 24
    // $8000 群=16KB バンク2（=8KB bank4,5）。$C000 群=8KB bank7。
    let s =
        Vrc6.initial
        |> fun st -> Vrc6.write v st 0x8000us 2uy // 16KB bank2
        |> fun st -> Vrc6.write v st 0xC000us 7uy // 8KB bank7

    Vrc6.cpuRead v s cart 0x8000us |> should equal 4uy // 16KB bank2 = 8KB bank4
    Vrc6.cpuRead v s cart 0xA000us |> should equal 5uy // 16KB bank2 後半 = 8KB bank5
    Vrc6.cpuRead v s cart 0xC000us |> should equal 7uy // 8KB bank7
    Vrc6.cpuRead v s cart 0xE000us |> should equal 15uy // 固定 最終 8KB bank15
    Vrc6.cpuRead v s cart 0xFFFFus |> should equal (byte (15 + 100))

[<Fact>]
let ``VRC6 PRG: 過大バンクを modulo wrap`` () =
    let cart = mkCart 24 8 // 8 バンク（64KB=4×16KB / 8×8KB）
    let v = Vrc6.variantFor6 24
    let s = Vrc6.write v Vrc6.initial 0xC000us 10uy
    Vrc6.cpuRead v s cart 0xC000us |> should equal 2uy

[<Fact>]
let ``VRC6 CHR: 8×1KB を $D000-$E003 のフルレジスタで直接指定`` () =
    let v = Vrc6.variantFor6 24

    let s =
        Vrc6.initial
        |> fun st -> Vrc6.write v st 0xD000us 0x10uy // R0=0x10
        |> fun st -> Vrc6.write v st 0xD003us 0x13uy // R3=0x13
        |> fun st -> Vrc6.write v st 0xE000us 0x20uy // R4=0x20
        |> fun st -> Vrc6.write v st 0xE003us 0x23uy // R7=0x23

    let offs = Vrc6.chrBankOffsets s
    offs.[0] |> should equal (0x10 * 0x400)
    offs.[3] |> should equal (0x13 * 0x400)
    offs.[4] |> should equal (0x20 * 0x400)
    offs.[7] |> should equal (0x23 * 0x400)

/// Vrc6 MapperState を生成する（Mapper.create 経由＝実 case を得る）。
let private mkVrc6State (mapper: int) =
    match Mapper.create (mkCart mapper 16) with
    | Some(Vrc6 _ as st) -> st
    | other -> failwithf "expected Vrc6 MapperState, got %A" other

[<Fact>]
let ``applyVrc6AudioWrite: $9000/$9002 が音源へ届き expansionLevel に反映される`` () =
    let st = mkVrc6State 24
    Mapper.expansionLevel st (mkCart 24 16) |> should equal 0 // 初期は無音
    Mapper.applyVrc6AudioWrite st 0x9000us 0x8Fuy
    Mapper.applyVrc6AudioWrite st 0x9002us 0x80uy

    Mapper.expansionLevel st (mkCart 24 16)
    |> should equal (15 * ExpansionVolume.Vrc6) // pulse1 DC volume=15

[<Fact>]
let ``applyVrc6AudioWrite: pulse2($A000) と saw($B000) も独立に届く`` () =
    let st = mkVrc6State 24
    Mapper.applyVrc6AudioWrite st 0xA000us 0x88uy // pulse2 DC volume=8
    Mapper.applyVrc6AudioWrite st 0xA002us 0x80uy // pulse2 enable

    Mapper.expansionLevel st (mkCart 24 16)
    |> should equal (8 * ExpansionVolume.Vrc6)

[<Fact>]
let ``applyVrc6AudioWrite: 非音源アドレス($8000/$B003)は音源を変えない`` () =
    let st = mkVrc6State 24
    Mapper.applyVrc6AudioWrite st 0x8000us 0x02uy
    Mapper.applyVrc6AudioWrite st 0xB003us 0x2Cuy
    Mapper.expansionLevel st (mkCart 24 16) |> should equal 0

[<Fact>]
let ``expansionLevel: VRC6 のデューティ比の比べで確保しない`` () =
    let st = mkVrc6State 24
    let cart = mkCart 24 16
    Mapper.applyVrc6AudioWrite st 0x9000us 0x3Fuy
    Mapper.applyVrc6AudioWrite st 0x9002us 0x80uy
    let mutable sum = 0

    for _ in 1..100 do
        Mapper.tickExpansionAudio st
        sum <- sum + Mapper.expansionLevel st cart

    let before = System.GC.GetAllocatedBytesForCurrentThread()

    for _ in 1..1000 do
        Mapper.tickExpansionAudio st
        sum <- sum + Mapper.expansionLevel st cart

    System.GC.GetAllocatedBytesForCurrentThread() - before |> should equal 0L
    sum |> should be (greaterThan 0)

[<Fact>]
let ``expansionLevel: 非 VRC6 マッパーは常に 0`` () =
    Mapper.expansionLevel Nrom (mkCart 0 4) |> should equal 0

[<Fact>]
let ``VRC6 mirror: $B003 bits3-2 で 4モード`` () =
    let v = Vrc6.variantFor6 24
    Vrc6.mirror (Vrc6.write v Vrc6.initial 0xB003us 0x00uy) |> should equal Vertical

    Vrc6.mirror (Vrc6.write v Vrc6.initial 0xB003us 0x04uy)
    |> should equal Horizontal

    Vrc6.mirror (Vrc6.write v Vrc6.initial 0xB003us 0x08uy)
    |> should equal SingleScreenLower

    Vrc6.mirror (Vrc6.write v Vrc6.initial 0xB003us 0x0Cuy)
    |> should equal SingleScreenUpper

[<Fact>]
let ``VRC6 PRG-RAM: $B003 bit7 で enable`` () =
    let v = Vrc6.variantFor6 24

    Vrc6.prgRamEnabled (Vrc6.write v Vrc6.initial 0xB003us 0x80uy)
    |> should equal true

    Vrc6.prgRamEnabled (Vrc6.write v Vrc6.initial 0xB003us 0x7Fuy)
    |> should equal false
