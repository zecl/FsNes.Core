module FsNes.Core.Tests.Unit.Mapper.Mapper86Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Jaleco JF-13（mapper 86）。$6000-$6FFF が [.CPP ..CC]、$7000-$7FFF は音声の uPD7756C（実装対象外）。
// 出典: NESdev INES_Mapper_086。本文は PRG を bits4-3 と書くが、ビット図の bits5-4 を採る

/// PRG 128KB・CHR 64KB。各 32KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (4 * 0x8000)

    for b in 0..3 do
        prg.[b * 0x8000] <- byte b

    let chr = Array.zeroCreate<byte> (64 * 0x400)

    for b in 0..63 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 86
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 8 // 8×8KB=64KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

[<Fact>]
let ``PRG: $6000 bits5-4 が 32KB バンクを選ぶ`` () =
    let cart = mkCart ()

    for bank in 0..3 do
        let s = Mapper86.write Mapper86.initial 0x6000us (byte (bank <<< 4))
        Mapper86.cpuRead s cart 0x8000us |> should equal (byte bank)

[<Fact>]
let ``PRG: bits5-4 以外のビットは PRG バンクに混ざらない`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0xCFuy // bit7/6 + bits3-0 を全部立て、bits5-4=00
    Mapper86.cpuRead s cart 0x8000us |> should equal 0uy

[<Fact>]
let ``PRG: 32KB 窓は $8000-$FFFF 全域を覆う`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0x20uy // bank2
    let baseOff = 2 * 0x8000
    Mapper86.cpuRead s cart 0x8000us |> should equal cart.PrgRom.[baseOff]
    Mapper86.cpuRead s cart 0xC000us |> should equal cart.PrgRom.[baseOff + 0x4000]
    Mapper86.cpuRead s cart 0xFFFFus |> should equal cart.PrgRom.[baseOff + 0x7FFF]

[<Fact>]
let ``power-on PRG デフォルト: bank0`` () =
    let cart = mkCart ()
    let offs = Mapper86.prgBankOffsets Mapper86.initial cart
    offs |> should equal [| 0; 0x2000; 0x4000; 0x6000 |] // 32KB バンク0 を 8KB×4 窓に割る

[<Fact>]
let ``prgBankOffsets: cpuRead と一致する`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0x30uy // bank3
    let offs = Mapper86.prgBankOffsets s cart

    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
    |> List.iteri (fun i addr -> Mapper86.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``CHR: $6000 bits1-0 が CHR 8KB バンクの下位2bit`` () =
    let cart = mkCart ()

    for bank in 0..3 do
        let s = Mapper86.write Mapper86.initial 0x6000us (byte bank)
        (Mapper86.chrBankOffsets s cart).[0] |> should equal (bank * 0x2000)

[<Fact>]
let ``CHR: $6000 bit6 が CHR バンクの bit2（4-7 番バンクへの唯一の経路）`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0x40uy // bit6 のみ → bank4
    (Mapper86.chrBankOffsets s cart).[0] |> should equal (4 * 0x2000)

    let s7 = Mapper86.write Mapper86.initial 0x6000us 0x43uy // bit6 + bits1-0=3 → bank7
    (Mapper86.chrBankOffsets s7 cart).[0] |> should equal (7 * 0x2000)

[<Fact>]
let ``CHR: bits5-4(PRG) と bit7 は CHR バンクに混ざらない`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0xB0uy // bit7 + bits5-4、CHR ビットは全部 0
    (Mapper86.chrBankOffsets s cart).[0] |> should equal 0

[<Fact>]
let ``chrBankOffsets: 8KB バンクを 1KB×8 スロットへ連番で展開する`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0x42uy // CHR bank6
    let offs = Mapper86.chrBankOffsets s cart
    offs |> should equal (Array.init 8 (fun i -> 6 * 0x2000 + i * 0x400))

[<Fact>]
let ``$7000 帯（ADPCM）書き込みは banking を変えない`` () =
    let cart = mkCart ()
    let s = Mapper86.write Mapper86.initial 0x6000us 0x31uy // PRG bank3 / CHR bank1
    let s2 = Mapper86.write s 0x7000us 0xFFuy // 音声レジスタへ全ビット
    Mapper86.cpuRead s2 cart 0x8000us |> should equal 3uy
    (Mapper86.chrBankOffsets s2 cart).[0] |> should equal (1 * 0x2000)

[<Fact>]
let ``decode=addr&0x7000 ゆえ $6FFF は banking・$7FFF は音声帯`` () =
    let cart = mkCart ()
    let viaBanking = Mapper86.write Mapper86.initial 0x6FFFus 0x10uy // → $6000 帯
    Mapper86.cpuRead viaBanking cart 0x8000us |> should equal 1uy

    let viaAudio = Mapper86.write viaBanking 0x7FFFus 0x20uy // → $7000 帯（banking 不変）
    Mapper86.cpuRead viaAudio cart 0x8000us |> should equal 1uy

[<Fact>]
let ``Mapper: mapper 86 は JalecoJf13 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(JalecoJf13 _) -> ()
    | other -> failwithf "mapper 86 が JalecoJf13 に解決されない: %A" other

[<Fact>]
let ``Mapper: mirror は header hardwired（制御レジスタ無し）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.currentMirror st cart |> should equal Horizontal

[<Fact>]
let ``Mapper: work RAM は持たない（レジスタ帯が $6000-$7FFF を占有）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.prgRamEnabled st |> should equal false

[<Fact>]
let ``Mapper: $8000 以降への書き込みでは banking が変わらない`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x8000us 0x30uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 0uy
