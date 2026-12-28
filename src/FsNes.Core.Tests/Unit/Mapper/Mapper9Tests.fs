module FsNes.Core.Tests.Unit.Mapper.Mapper9Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

/// 各 8KB バンクの先頭にバンク番号 b、末尾(+0x1FFF)に b+100 を書いた MMC2 カートリッジ。
let private mkCart (prgBank8: int) =
    let prg = Array.zeroCreate<byte> (prgBank8 * 0x2000)

    for b in 0 .. prgBank8 - 1 do
        prg.[b * 0x2000] <- byte b
        prg.[b * 0x2000 + 0x1FFF] <- byte (b + 100)

    { Header =
        { Mapper = 9
          PrgBanks = prgBank8 / 2 // 16KB 単位のヘッダ値（参考・cpuRead は Length 基準）
          ChrBanks = 16 // CHR 128KB（ラッチ用）
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (128 * 1024)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``MMC2 $8000-$9FFF は $A000 レジスタ選択の 8KB 可変バンク`` () =
    let cart = mkCart 8 // 8 バンク（64KB）
    Mapper9.cpuRead Mapper9.initial cart 0x8000us |> should equal 0uy
    let s3 = Mapper9.write Mapper9.initial 0xA000us 3uy
    Mapper9.cpuRead s3 cart 0x8000us |> should equal 3uy
    Mapper9.cpuRead s3 cart 0x9FFFus |> should equal (byte (3 + 100))

[<Fact>]
let ``MMC2 $A000/$C000/$E000 はレジスタ非依存で last 3 バンク固定`` () =
    let cart = mkCart 8 // N=8 → 固定 $A000=5 / $C000=6 / $E000=7
    let s2 = Mapper9.write Mapper9.initial 0xA000us 2uy
    Mapper9.cpuRead s2 cart 0xA000us |> should equal 5uy
    Mapper9.cpuRead s2 cart 0xC000us |> should equal 6uy
    Mapper9.cpuRead s2 cart 0xE000us |> should equal 7uy
    Mapper9.cpuRead s2 cart 0xFFFFus |> should equal (byte (7 + 100))

[<Fact>]
let ``MMC2 PRG レジスタは過大値を modulo wrap`` () =
    let cart = mkCart 8
    let s = Mapper9.write Mapper9.initial 0xA000us 10uy // 10 % 8 = 2
    Mapper9.cpuRead s cart 0x8000us |> should equal 2uy

[<Fact>]
let ``MMC2 $F000 bit0=0 は Vertical・1 は Horizontal`` () =
    let sV = Mapper9.write Mapper9.initial 0xF000us 0uy
    Mapper9.mirror sV |> should equal Vertical
    let sH = Mapper9.write Mapper9.initial 0xF000us 1uy
    Mapper9.mirror sH |> should equal Horizontal

[<Fact>]
let ``MMC2 PRG バンク書込はミラーを変えない`` () =
    let s = Mapper9.write Mapper9.initial 0xA000us 3uy
    Mapper9.mirror s |> should equal Vertical // 初期 Vertical のまま

[<Fact>]
let ``MMC2 prgBankOffsets は cpuRead と同じ窓を 8KB 粒度で導出`` () =
    let cart = mkCart 8
    let s = Mapper9.write Mapper9.initial 0xA000us 3uy
    let offs = Mapper9.prgBankOffsets s cart
    offs.[0] |> should equal (3 * 0x2000) // $8000 = bank3
    offs.[1] |> should equal (5 * 0x2000) // $A000 = 固定 N-3=5
    offs.[2] |> should equal (6 * 0x2000) // $C000 = N-2=6
    offs.[3] |> should equal (7 * 0x2000) // $E000 = N-1=7

[<Fact>]
let ``Mapper.create は mapper=9 を Mmc2 にマップ`` () =
    match Mapper.create (mkCart 8) with
    | Some(Mmc2 _) -> ()
    | other -> failwithf "expected Mmc2, got %A" other

[<Fact>]
let ``Mapper ディスパッチ: MMC2 の cpuWrite→cpuRead・mirror・prgRam`` () =
    let cart = mkCart 8
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0xA000us 3uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 3uy
    let st3 = Mapper.cpuWrite st2 cart 0xF000us 1uy
    Mapper.currentMirror st3 cart |> should equal Horizontal
    Mapper.prgRamEnabled st3 |> should equal false

[<Fact>]
let ``Mapper.applyChrWrite: MMC2 は $B000-$E000 をラッチへ・非MMC2/4 は no-op`` () =
    let cart = mkCart 8
    let st = Mapper.create cart |> Option.get
    Mapper.applyChrWrite st 0xB000us 2uy
    let latch = Mapper.chrLatch st |> Option.get
    (latch.ChrBankOffsets(128 * 1024)).[0] |> should equal (2 * 0x1000)
    Mapper.applyChrWrite Nrom 0xB000us 5uy
    Mapper.chrLatch Nrom |> should equal None
