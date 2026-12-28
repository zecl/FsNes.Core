module FsNes.Core.Tests.Unit.Mapper.Mapper7Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

/// 各 32KB バンクの先頭にバンク番号 b、末尾(+0x7FFF)に b+100 を書いた AxROM カートリッジ。
let private mkCart (prgBanks32: int) =
    let prg = Array.zeroCreate<byte> (prgBanks32 * 0x8000)

    for b in 0 .. prgBanks32 - 1 do
        prg.[b * 0x8000] <- byte b
        prg.[b * 0x8000 + 0x7FFF] <- byte (b + 100)

    { Header =
        { Mapper = 7
          PrgBanks = prgBanks32 * 2 // 16KB 単位
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||]
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``AxROM $8000-$FFFF は選択中の 32KB バンクを読む`` () =
    let cart = mkCart 4
    Mapper7.cpuRead Mapper7.initial cart 0x8000us |> should equal 0uy
    let s2 = Mapper7.write Mapper7.initial 2uy
    Mapper7.cpuRead s2 cart 0x8000us |> should equal 2uy
    Mapper7.cpuRead s2 cart 0xFFFFus |> should equal (byte (2 + 100)) // 32KB バンク末尾

[<Fact>]
let ``AxROM は PRG バンクを実バンク数で modulo wrap`` () =
    let cart = mkCart 4 // numBanks32 = 4
    let s = Mapper7.write Mapper7.initial 6uy
    Mapper7.cpuRead s cart 0x8000us |> should equal 2uy

[<Fact>]
let ``AxROM の単画面ミラーは bit4 で Lower/Upper を切替える`` () =
    Mapper7.mirror (Mapper7.write Mapper7.initial 0x00uy)
    |> should equal SingleScreenLower // bit4=0

    Mapper7.mirror (Mapper7.write Mapper7.initial 0x10uy)
    |> should equal SingleScreenUpper // bit4=1

    let cart = mkCart 4

    Mapper7.cpuRead (Mapper7.write Mapper7.initial 0x12uy) cart 0x8000us
    |> should equal 2uy // 0x12&0x0F=2

[<Fact>]
let ``AxROM は bit4 セットでミラーは変わるが PRG バンクは 0 のまま（マスクが bit4 を除去）`` () =
    let cart = mkCart 4
    let s = Mapper7.write Mapper7.initial 0x10uy
    Mapper7.mirror s |> should equal SingleScreenUpper
    Mapper7.cpuRead s cart 0x8000us |> should equal 0uy // 0x10&0x0F=0

[<Fact>]
let ``Mapper.create は mapper=7 を Axrom にマップ`` () =
    match Mapper.create (mkCart 4) with
    | Some(Axrom _) -> ()
    | other -> failwithf "expected Axrom, got %A" other

[<Fact>]
let ``Mapper ディスパッチ: AxROM の cpuWrite→cpuRead・動的mirror・chr・prgRam`` () =
    let cart = mkCart 4
    let st = Mapper.create cart |> Option.get
    let st2 = Mapper.cpuWrite st cart 0x8000us 0x12uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 2uy
    Mapper.currentMirror st2 cart |> should equal SingleScreenUpper

    Mapper.chrBankOffsets st2 cart
    |> should equal [| 0; 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00 |]

    Mapper.prgRamEnabled st2 |> should equal false
