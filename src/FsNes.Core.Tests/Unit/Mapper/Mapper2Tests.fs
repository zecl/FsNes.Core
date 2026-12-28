module FsNes.Core.Tests.Unit.Mapper.Mapper2Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

/// 各 16KB バンクの先頭にバンク番号 b、末尾(+0x3FFF)に b+100 を書いた UxROM カートリッジ。
let private mkCart (prgBanks: int) =
    let prg = Array.zeroCreate<byte> (prgBanks * 0x4000)

    for b in 0 .. prgBanks - 1 do
        prg.[b * 0x4000] <- byte b
        prg.[b * 0x4000 + 0x3FFF] <- byte (b + 100)

    { Header =
        { Mapper = 2
          PrgBanks = prgBanks
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``UxROM $8000-$BFFF は選択中の可変バンクを読む`` () =
    let cart = mkCart 8
    Mapper2.cpuRead Mapper2.initial cart 0x8000us |> should equal 0uy
    let s3 = Mapper2.write Mapper2.initial 3uy
    Mapper2.cpuRead s3 cart 0x8000us |> should equal 3uy
    Mapper2.cpuRead s3 cart 0xBFFFus |> should equal (byte (3 + 100))

[<Fact>]
let ``UxROM $C000-$FFFF は reg に関係なく最終バンク固定`` () =
    let cart = mkCart 8 // 最終バンク = 7
    let s5 = Mapper2.write Mapper2.initial 5uy
    Mapper2.cpuRead s5 cart 0xC000us |> should equal 7uy // 最終バンク先頭
    Mapper2.cpuRead s5 cart 0xFFFFus |> should equal (byte (7 + 100)) // 最終バンク末尾
    let s2 = Mapper2.write s5 2uy
    Mapper2.cpuRead s2 cart 0xC000us |> should equal 7uy

[<Fact>]
let ``UxROM の write はバンクを確定する`` () =
    (Mapper2.write Mapper2.initial 4uy).PrgBank |> should equal 4

[<Fact>]
let ``UxROM は reg がバンク数超なら modulo wrap（out-of-bounds 防止）`` () =
    let cart = mkCart 8 // numBanks 8
    let s = Mapper2.write Mapper2.initial 10uy
    Mapper2.cpuRead s cart 0x8000us |> should equal 2uy

[<Fact>]
let ``Mapper.create は mapper=2 を Uxrom にマップ`` () =
    match Mapper.create (mkCart 8) with
    | Some(Uxrom _) -> ()
    | other -> failwithf "expected Uxrom, got %A" other

[<Fact>]
let ``Mapper ディスパッチ: UxROM の cpuWrite→cpuRead・mirror・chr・prgRam`` () =
    let cart = mkCart 8
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0x8000us 3uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 3uy
    Mapper.currentMirror st2 cart |> should equal Horizontal

    Mapper.chrBankOffsets st2 cart
    |> should equal [| 0; 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00 |]

    Mapper.prgRamEnabled st2 |> should equal false

[<Fact>]
let ``CHR-RAM は書込→読戻しできる`` () =
    // ChrRom 長さ 0 → PpuBus が 8KB CHR-RAM を確保。
    let bus = PpuBus([||], Horizontal)
    bus.Write(0x0000us, 0xABuy)
    bus.Peek 0x0000us |> should equal 0xABuy
    bus.Write(0x1FFFus, 0xCDuy)
    bus.Peek 0x1FFFus |> should equal 0xCDuy
