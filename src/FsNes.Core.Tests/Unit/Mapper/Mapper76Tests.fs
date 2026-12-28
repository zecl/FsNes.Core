module FsNes.Core.Tests.Unit.Mapper.Mapper76Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// PRG は 8KB・CHR は 2KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 76
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical // NAMCOT-3446 は hardwired vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000)) // 各 8KB バンクを番号で埋める
      ChrRom = Array.init chrSize (fun i -> byte (i / 0x800)) // 各 2KB バンクを番号で埋める
      PrgRam = Array.zeroCreate<byte> 8192 }

// $8000=bank select / $8001=bank data を続けて書く
let private selectData (st: MapperState) (cart: Cartridge) (reg: byte) (value: byte) : MapperState =
    let st1 = Mapper.cpuWrite st cart 0x8000us reg
    Mapper.cpuWrite st1 cart 0x8001us value

[<Fact>]
let ``create は mapper 76 で Namcot76 を返す`` () =
    Mapper.create (mkCart (128 * 1024) (128 * 1024))
    |> should equal (Some(Namcot76 Mapper76.initial))

[<Fact>]
let ``$8000(even) で bank select・$8001(odd) で bank data を格納`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = selectData (Namcot76 Mapper76.initial) cart 6uy 3uy

    st
    |> should
        equal
        (Namcot76
            { BankSelect = 6uy
              Banks = [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 3uy; 0uy |] })

[<Fact>]
let ``PRG: R6 が $8000 窓・R7 が $A000 窓を選ぶ`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // PRG 128KB = 16 の 8KB バンク

    let st =
        selectData (selectData (Namcot76 Mapper76.initial) cart 6uy 3uy) cart 7uy 5uy

    Mapper.cpuRead st cart 0x8000us |> should equal 3uy // R6 → bank 3
    Mapper.cpuRead st cart 0xA000us |> should equal 5uy // R7 → bank 5

[<Fact>]
let ``PRG: $C000 は secondLast 固定・$E000 は last 固定`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 16 バンク → last=15 / secondLast=14

    let st =
        selectData (selectData (Namcot76 Mapper76.initial) cart 6uy 1uy) cart 7uy 2uy

    Mapper.cpuRead st cart 0xC000us |> should equal 14uy // secondLast
    Mapper.cpuRead st cart 0xE000us |> should equal 15uy // last

[<Fact>]
let ``mode ビット無し: $8000 の bit6/7 は R index に影響しない`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = selectData (Namcot76 Mapper76.initial) cart 0xC6uy 2uy
    Mapper.cpuRead st cart 0x8000us |> should equal 2uy // R6 = bank 2

[<Fact>]
let ``PRG バンクは % numBank8 でクランプ（過大選択）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 16 バンク
    let st = selectData (Namcot76 Mapper76.initial) cart 6uy 20uy // 20 % 16 = 4
    Mapper.cpuRead st cart 0x8000us |> should equal 4uy

[<Fact>]
let ``CHR: R2..R5 各 2KB を 1KB×2 スロットに展開`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        (Namcot76 Mapper76.initial, [ 2uy, 1uy; 3uy, 2uy; 4uy, 3uy; 5uy, 4uy ])
        ||> List.fold (fun s (reg, v) -> selectData s cart reg v)

    let offs = Mapper.chrBankOffsets st cart
    offs.Length |> should equal 8
    offs.[0] |> should equal 0x0800 // R2=1 → 1*0x800
    offs.[1] |> should equal 0x0C00 // +1KB
    offs.[2] |> should equal 0x1000 // R3=2 → 2*0x800
    offs.[3] |> should equal 0x1400
    offs.[4] |> should equal 0x1800 // R4=3 → 3*0x800
    offs.[5] |> should equal 0x1C00
    offs.[6] |> should equal 0x2000 // R5=4 → 4*0x800
    offs.[7] |> should equal 0x2400

[<Fact>]
let ``CHR バンクは chr 2KB バンク数でクランプ（過大選択）`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // CHR 32KB = 16 の 2KB バンク
    let st = selectData (Namcot76 Mapper76.initial) cart 2uy 20uy // R2=20 → 20 % 16 = 4
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal 0x2000 // 4*0x800

[<Fact>]
let ``mirror は header 固定（Vertical）・PRG-RAM 無し`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = Namcot76 Mapper76.initial
    Mapper.currentMirror st cart |> should equal Vertical
    Mapper.prgRamEnabled st |> should equal false
