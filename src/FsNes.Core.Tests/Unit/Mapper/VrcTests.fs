module FsNes.Core.Tests.Unit.Mapper.VrcTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

/// 各 8KB PRG バンク先頭に bank 番号、末尾(+0x1FFF)に bank+100 を書いた VRC カートリッジ。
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

// Konami VRC2 / VRC4（mapper 21 / 22 / 23 / 25）。違いはレジスタを選ぶ A0 / A1 の配線だけ。
// submapper が無いとき、21 / 23 / 25 は VRC4 として両方の配線を受け、22 は VRC2a とする

[<Fact>]
let ``variantFor は mapper 番号を variant にマップ`` () =
    (Vrc.variantFor 22).IsVrc2 |> should equal true
    (Vrc.variantFor 22).Chr9bitShift |> should equal true
    (Vrc.variantFor 21).IsVrc2 |> should equal false
    (Vrc.variantFor 23).IsVrc2 |> should equal false
    (Vrc.variantFor 25).IsVrc2 |> should equal false

[<Fact>]
let ``regIndex(22 VRC2a): A0=A1 / A1=A0`` () =
    let v = Vrc.variantFor 22
    // VRC2a は A0=A1(bit1)・A1=A0(bit0)。
    Vrc.regIndex v 0x8000us |> should equal 0 // bit0=0,bit1=0
    Vrc.regIndex v 0x8002us |> should equal 1 // bit1=1 → sub0=1
    Vrc.regIndex v 0x8001us |> should equal 2 // bit0=1 → sub1=1
    Vrc.regIndex v 0x8003us |> should equal 3 // bit0=1,bit1=1

[<Fact>]
let ``regIndex(23 VRC4f): A0=A0 / A1=A1（素直）`` () =
    let v = Vrc.variantFor 23
    Vrc.regIndex v 0x8000us |> should equal 0
    Vrc.regIndex v 0x8001us |> should equal 1 // bit0=1 → sub0
    Vrc.regIndex v 0x8002us |> should equal 2 // bit1=1 → sub1
    Vrc.regIndex v 0x8003us |> should equal 3

[<Fact>]
let ``regIndex(23 wire-both): VRC4e の A2/A3 も同じ sub を返す`` () =
    let v = Vrc.variantFor 23
    // VRC4f（A0 / A1）と VRC4e（A2 / A3）の両方を受ける
    // $8004(bit2=1)=VRC4e の sub0 → sub0=1。$8008(bit3=1)=VRC4e の sub1 → sub1=1。
    Vrc.regIndex v 0x8004us |> should equal 1 // VRC4e A2 → sub0
    Vrc.regIndex v 0x8008us |> should equal 2 // VRC4e A3 → sub1
    Vrc.regIndex v 0x800Cus |> should equal 3 // 両方

[<Fact>]
let ``regIndex(21 wire-both): VRC4a(A1/A2) 主 + VRC4c(A6/A7) 副`` () =
    let v = Vrc.variantFor 21
    // VRC4a: A0=A1(bit1)/A1=A2(bit2)。
    Vrc.regIndex v 0x8002us |> should equal 1 // A1 → sub0
    Vrc.regIndex v 0x8004us |> should equal 2 // A2 → sub1
    // VRC4c: A0=A6($x040)/A1=A7($x080)。wire-both で同じ sub。
    Vrc.regIndex v 0x8040us |> should equal 1 // A6 → sub0
    Vrc.regIndex v 0x8080us |> should equal 2 // A7 → sub1

[<Fact>]
let ``regIndex(25 VRC4b): A0=A1 / A1=A0（21 と逆順）`` () =
    let v = Vrc.variantFor 25
    // VRC4b: A0=A1(bit1)/A1=A0(bit0)。
    Vrc.regIndex v 0x8002us |> should equal 1 // A1 → sub0
    Vrc.regIndex v 0x8001us |> should equal 2 // A0 → sub1
    // VRC4d 副: A0=A3(bit3)/A1=A2(bit2)。
    Vrc.regIndex v 0x8008us |> should equal 1 // A3 → sub0
    Vrc.regIndex v 0x8004us |> should equal 2 // A2 → sub1

[<Fact>]
let ``regGroup は addr 上位 nibble でレジスタ群を返す（sub 無関係）`` () =
    Vrc.regGroup 0x8003us |> should equal 0x8000
    Vrc.regGroup 0x9002us |> should equal 0x9000
    Vrc.regGroup 0xB001us |> should equal 0xB000
    Vrc.regGroup 0xE003us |> should equal 0xE000

[<Fact>]
let ``VRC2(22): $8000/$A000 可変・$C000=最終-1/$E000=最終 固定`` () =
    let cart = mkCart 22 16 // 16 バンク（128KB）
    let v = Vrc.variantFor 22

    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0x8000us 3uy
        |> fun st -> Vrc.write v st 0xA000us 5uy

    Vrc.cpuRead v s cart 0x8000us |> should equal 3uy // $8000=可変 bank3
    Vrc.cpuRead v s cart 0xA000us |> should equal 5uy // $A000=可変 bank5
    Vrc.cpuRead v s cart 0xC000us |> should equal 14uy // 固定 最終-1=14
    Vrc.cpuRead v s cart 0xE000us |> should equal 15uy // 固定 最終=15
    Vrc.cpuRead v s cart 0xFFFFus |> should equal (byte (15 + 100))

[<Fact>]
let ``VRC4 swap0: $8000 可変・$C000 固定（VRC2 と同レイアウト）`` () =
    let cart = mkCart 21 16
    let v = Vrc.variantFor 21
    let s = Vrc.write v Vrc.initial 0x8000us 2uy
    Vrc.cpuRead v s cart 0x8000us |> should equal 2uy // 可変
    Vrc.cpuRead v s cart 0xC000us |> should equal 14uy // 固定 最終-1

[<Fact>]
let ``VRC4 swap1(sub2 = PRG-swap レジスタ): $8000 固定(最終-1)・$C000 可変`` () =
    let cart = mkCart 21 16
    let v = Vrc.variantFor 21
    // VRC4a は A0=A1(bit1)・A1=A2(bit2) なので、sub2 は $9004
    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0x8000us 2uy
        |> fun st -> Vrc.write v st 0x9004us 0x02uy // sub2 = swap mode 1（値 bit1=1）

    Vrc.cpuRead v s cart 0x8000us |> should equal 14uy // 固定 最終-1
    Vrc.cpuRead v s cart 0xC000us |> should equal 2uy // 可変 bank2
    Vrc.cpuRead v s cart 0xE000us |> should equal 15uy // 常に最終固定

[<Fact>]
let ``VRC PRG レジスタは過大バンクを modulo wrap`` () =
    let cart = mkCart 22 8 // 8 バンク
    let v = Vrc.variantFor 22
    let s = Vrc.write v Vrc.initial 0x8000us 10uy // 10 % 8 = 2
    Vrc.cpuRead v s cart 0x8000us |> should equal 2uy

[<Fact>]
let ``VRC PRG レジスタは下位6bitのみ（bit7-6 無視）`` () =
    let cart = mkCart 22 64 // 64 バンク（512KB・6bit=0..63 全域）
    let v = Vrc.variantFor 22
    let s = Vrc.write v Vrc.initial 0x8000us 0x3Fuy // 63
    Vrc.cpuRead v s cart 0x8000us |> should equal 63uy

[<Fact>]
let ``VRC4 CHR: lo/hi 2アドレスで 1KB バンクを合成`` () =
    let v = Vrc.variantFor 23 // VRC4f（A0=A0/A1=A1・素直）
    // bank0($0000)=$B000(lo)/$B001(hi)。lo=0x5・hi=0x1 → bank = 0x15 = 21。
    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0xB000us 0x05uy // bank0 low 4bit
        |> fun st -> Vrc.write v st 0xB001us 0x01uy // bank0 high nibble

    (Vrc.chrBankOffsets v s).[0] |> should equal (0x15 * 0x400)

[<Fact>]
let ``VRC4 CHR: 8 バンクが各 lo/hi ペアにマップ`` () =
    let v = Vrc.variantFor 23
    // bank7($1C00)=$E002(lo)/$E003(hi)。lo=0x3・hi=0x2 → bank=0x23=35。
    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0xE002us 0x03uy
        |> fun st -> Vrc.write v st 0xE003us 0x02uy

    (Vrc.chrBankOffsets v s).[7] |> should equal (0x23 * 0x400)

[<Fact>]
let ``VRC4 CHR: bank4($1000)=$D000/$D001`` () =
    let v = Vrc.variantFor 23

    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0xD000us 0x08uy // bank4 lo
        |> fun st -> Vrc.write v st 0xD001us 0x00uy // bank4 hi

    (Vrc.chrBankOffsets v s).[4] |> should equal (8 * 0x400)

[<Fact>]
let ``VRC2a CHR: 値 >>1 quirk（最終合成値を右シフト）`` () =
    let v = Vrc.variantFor 22 // VRC2a
    // VRC2a は CHR 合成値を >>1。lo=0x08/hi=0x00 → 合成 0x08 → >>1 = 0x04。
    let s =
        Vrc.initial
        |> fun st -> Vrc.write v st 0xB000us 0x08uy
        |> fun st -> Vrc.write v st 0xB001us 0x00uy

    (Vrc.chrBankOffsets v s).[0] |> should equal (4 * 0x400)

[<Fact>]
let ``VRC4 CHR: lo/hi 独立更新（片方書換で他 bit 保持）`` () =
    let v = Vrc.variantFor 23

    let s0 =
        Vrc.initial
        |> fun st -> Vrc.write v st 0xB000us 0x0Fuy // lo=0xF
        |> fun st -> Vrc.write v st 0xB001us 0x03uy // hi=0x3 → bank=0x3F

    (Vrc.chrBankOffsets v s0).[0] |> should equal (0x3F * 0x400)
    let s1 = Vrc.write v s0 0xB000us 0x02uy
    (Vrc.chrBankOffsets v s1).[0] |> should equal (0x32 * 0x400)

[<Fact>]
let ``VRC4 mirror: $9000 下位2bit で 4モード`` () =
    let v = Vrc.variantFor 23 // VRC4f（$9000=sub0）
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 0uy) |> should equal Vertical
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 1uy) |> should equal Horizontal

    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 2uy)
    |> should equal SingleScreenLower

    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 3uy)
    |> should equal SingleScreenUpper

[<Fact>]
let ``VRC2 mirror: $9000 下位1bit で 2モードのみ`` () =
    let v = Vrc.variantFor 22 // VRC2a
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 0uy) |> should equal Vertical
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 1uy) |> should equal Horizontal
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 2uy) |> should equal Vertical
    Vrc.mirror (Vrc.write v Vrc.initial 0x9000us 3uy) |> should equal Horizontal

// 出典: NESdev。$9002 / $9003 は VRC4 では PRG の制御、VRC2 ではミラー

[<Fact>]
let ``VRC4: sub3($9003 相当)も PRG control（mirror でない）`` () =
    let v = Vrc.variantFor 23 // VRC4f（A0=A0/A1=A1）
    let s = Vrc.write v Vrc.initial 0x9003us 0x02uy
    let cart = mkCart 23 16
    let s2 = Vrc.write v s 0x8000us 2uy
    Vrc.cpuRead v s2 cart 0x8000us |> should equal 14uy // swap=true → 固定 最終-1
    Vrc.mirror s2 |> should equal Vertical

[<Fact>]
let ``VRC2: $9002/$9003 も mirror（全 sub が mirror）`` () =
    let v = Vrc.variantFor 22 // VRC2a
    // VRC2a は A0=A1 なので $9002 は sub1
    Vrc.mirror (Vrc.write v Vrc.initial 0x9002us 1uy) |> should equal Horizontal
    Vrc.mirror (Vrc.write v Vrc.initial 0x9003us 1uy) |> should equal Horizontal

[<Fact>]
let ``Mapper.create は 21/22/23/25 を Vrc にマップ`` () =
    for m in [ 21; 22; 23; 25 ] do
        match Mapper.create (mkCart m 16) with
        | Some(MapperState.Vrc _) -> ()
        | other -> failwithf "mapper %d: expected Vrc, got %A" m other

[<Fact>]
let ``Mapper ディスパッチ: VRC cpuWrite→cpuRead・mirror`` () =
    let cart = mkCart 23 16
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0x8000us 3uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 3uy
    let st3 = Mapper.cpuWrite st2 cart 0x9000us 2uy
    Mapper.currentMirror st3 cart |> should equal SingleScreenLower

[<Fact>]
let ``Mapper ディスパッチ: VRC chrBankOffsets`` () =
    let cart = mkCart 23 16
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0xB000us 5uy
    let st3 = Mapper.cpuWrite st2 cart 0xB001us 1uy
    (Mapper.chrBankOffsets st3 cart).[0] |> should equal (0x15 * 0x400)

[<Fact>]
let ``applyVrcIrqWrite: VRC4 の $F000 群が IRQ カウンタへ届く`` () =
    let cart = mkCart 23 16 // VRC4f（$F000=sub0/F001=sub1/F002=sub2/F003=sub3）
    let st = Mapper.create cart |> Option.get
    Mapper.applyVrcIrqWrite st 0xF000us 0xFuy
    Mapper.applyVrcIrqWrite st 0xF001us 0xFuy
    Mapper.applyVrcIrqWrite st 0xF002us 0x06uy
    let irq = Mapper.vrcIrq st |> Option.get
    irq.Pending |> should equal false
    irq.TickCpuCycle() // clock 時 $FF → 発火
    irq.Pending |> should equal true
    Mapper.applyVrcIrqWrite st 0xF003us 0uy
    irq.Pending |> should equal false

[<Fact>]
let ``applyVrcIrqWrite: VRC2 は IRQ 無し（$F000 no-op）`` () =
    let cart = mkCart 22 16 // VRC2a
    let st = Mapper.create cart |> Option.get
    Mapper.applyVrcIrqWrite st 0xF000us 0xFuy
    Mapper.applyVrcIrqWrite st 0xF002us 0x06uy
    let irq = Mapper.vrcIrq st |> Option.get

    for _ in 1..300 do
        irq.TickCpuCycle()

    irq.Pending |> should equal false
