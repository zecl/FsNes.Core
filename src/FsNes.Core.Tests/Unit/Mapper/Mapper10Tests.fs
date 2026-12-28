module FsNes.Core.Tests.Unit.Mapper.Mapper10Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

/// 各 16KB バンクの先頭にバンク番号 b、末尾(+0x3FFF)に b+100 を書いた MMC4 カートリッジ。
let private mkCart (prgBank16: int) =
    let prg = Array.zeroCreate<byte> (prgBank16 * 0x4000)

    for b in 0 .. prgBank16 - 1 do
        prg.[b * 0x4000] <- byte b
        prg.[b * 0x4000 + 0x3FFF] <- byte (b + 100)

    { Header =
        { Mapper = 10
          PrgBanks = prgBank16
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (128 * 1024)
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``MMC4 $8000-$BFFF は $A000 選択の 16KB 可変バンク`` () =
    let cart = mkCart 4 // 4 バンク（64KB）
    Mapper10.cpuRead Mapper10.initial cart 0x8000us |> should equal 0uy
    let s2 = Mapper10.write Mapper10.initial 0xA000us 2uy
    Mapper10.cpuRead s2 cart 0x8000us |> should equal 2uy
    Mapper10.cpuRead s2 cart 0xBFFFus |> should equal (byte (2 + 100))

[<Fact>]
let ``MMC4 $C000-$FFFF はレジスタ非依存で最終 16KB バンク固定`` () =
    let cart = mkCart 4 // 最終 = bank3
    let s1 = Mapper10.write Mapper10.initial 0xA000us 1uy
    Mapper10.cpuRead s1 cart 0xC000us |> should equal 3uy
    Mapper10.cpuRead s1 cart 0xFFFFus |> should equal (byte (3 + 100))

[<Fact>]
let ``MMC4 PRG レジスタは過大値を modulo wrap`` () =
    let cart = mkCart 4
    let s = Mapper10.write Mapper10.initial 0xA000us 6uy // 6 % 4 = 2
    Mapper10.cpuRead s cart 0x8000us |> should equal 2uy

[<Fact>]
let ``MMC4 $F000 bit0=0 は Vertical・1 は Horizontal`` () =
    Mapper10.mirror (Mapper10.write Mapper10.initial 0xF000us 0uy)
    |> should equal Vertical

    Mapper10.mirror (Mapper10.write Mapper10.initial 0xF000us 1uy)
    |> should equal Horizontal

[<Fact>]
let ``MMC4 prgBankOffsets は可変/固定を 8KB 粒度で導出`` () =
    let cart = mkCart 4 // N=4（16KB 単位）
    let s = Mapper10.write Mapper10.initial 0xA000us 1uy // 可変 = bank1（16KB）
    let offs = Mapper10.prgBankOffsets s cart
    offs.[0] |> should equal (1 * 0x4000) // $8000 = bank1 先頭（16KB の前半 8KB）
    offs.[1] |> should equal (1 * 0x4000 + 0x2000) // $A000 = bank1 後半 8KB
    offs.[2] |> should equal (3 * 0x4000) // $C000 = 最終 bank3 前半
    offs.[3] |> should equal (3 * 0x4000 + 0x2000) // $E000 = 最終 bank3 後半

[<Fact>]
let ``Mapper.create は mapper=10 を Mmc4 にマップ`` () =
    match Mapper.create (mkCart 4) with
    | Some(Mmc4 _) -> ()
    | other -> failwithf "expected Mmc4, got %A" other

[<Fact>]
let ``Mapper ディスパッチ: MMC4 の cpuWrite→cpuRead・mirror・prgRam=true`` () =
    let cart = mkCart 4
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0xA000us 2uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 2uy
    Mapper.currentMirror st2 cart |> should equal Vertical // 初期
    Mapper.prgRamEnabled st2 |> should equal true
