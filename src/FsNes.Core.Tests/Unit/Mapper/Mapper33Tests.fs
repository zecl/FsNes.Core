module FsNes.Core.Tests.Unit.Mapper.Mapper33Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Taito TC0190（mapper 33）。出典: NESdev INES_Mapper_033

/// PRG 128KB・CHR 256KB。各 8KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (256 * 0x400)

    for b in 0..255 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 33
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 32 // 32×8KB=256KB
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

[<Fact>]
let ``PRG: $8000/$8001 が 8KB 可変・$C000/$E000 は固定最終2バンク`` () =
    let cart = mkCart ()

    let s =
        Mapper33.initial Vertical
        |> fun st -> Mapper33.write st 0x8000us 5uy // $8000-$9FFF = bank5
        |> fun st -> Mapper33.write st 0x8001us 9uy // $A000-$BFFF = bank9

    Mapper33.cpuRead s cart 0x8000us |> should equal 5uy
    Mapper33.cpuRead s cart 0xA000us |> should equal 9uy
    Mapper33.cpuRead s cart 0xC000us |> should equal 14uy // 固定 最終-1
    Mapper33.cpuRead s cart 0xE000us |> should equal 15uy // 固定 最終

[<Fact>]
let ``PRG: bank select は value&0x3F（bit6=mirror / bit7 未使用を巻き込まない）`` () =
    let cart = mkCart ()
    let s = Mapper33.write (Mapper33.initial Vertical) 0x8000us 0xC5uy // bit7+bit6 立てて bank5
    Mapper33.cpuRead s cart 0x8000us |> should equal 5uy

[<Fact>]
let ``power-on PRG デフォルト: 可変2窓=0・固定2窓=最終2バンク`` () =
    let cart = mkCart () // 16×8KB
    let offs = Mapper33.prgBankOffsets (Mapper33.initial Vertical) cart
    offs.[0] |> should equal 0
    offs.[1] |> should equal 0
    offs.[2] |> should equal (14 * 0x2000)
    offs.[3] |> should equal (15 * 0x2000)

[<Fact>]
let ``prgBankOffsets: cpuRead と一致する`` () =
    let cart = mkCart ()

    let s =
        Mapper33.initial Vertical
        |> fun st -> Mapper33.write st 0x8000us 3uy
        |> fun st -> Mapper33.write st 0x8001us 12uy

    let offs = Mapper33.prgBankOffsets s cart

    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
    |> List.iteri (fun i addr -> Mapper33.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``CHR: $8002/$8003 は 2KB バンク（1KB スロット 0-3 へ value*2 と value*2+1 で展開）`` () =
    let cart = mkCart ()

    let s =
        Mapper33.initial Vertical
        |> fun st -> Mapper33.write st 0x8002us 3uy // → 1KB bank 6,7
        |> fun st -> Mapper33.write st 0x8003us 10uy // → 1KB bank 20,21

    let offs = Mapper33.chrBankOffsets s cart
    offs.[0] |> should equal (6 * 0x400)
    offs.[1] |> should equal (7 * 0x400)
    offs.[2] |> should equal (20 * 0x400)
    offs.[3] |> should equal (21 * 0x400)

[<Fact>]
let ``CHR: $A000-$A003 は 1KB バンク（スロット 4-7）`` () =
    let cart = mkCart ()

    let s =
        Mapper33.initial Vertical
        |> fun st -> Mapper33.write st 0xA000us 100uy
        |> fun st -> Mapper33.write st 0xA001us 101uy
        |> fun st -> Mapper33.write st 0xA002us 102uy
        |> fun st -> Mapper33.write st 0xA003us 103uy

    let offs = Mapper33.chrBankOffsets s cart
    offs.[4] |> should equal (100 * 0x400)
    offs.[5] |> should equal (101 * 0x400)
    offs.[6] |> should equal (102 * 0x400)
    offs.[7] |> should equal (103 * 0x400)

[<Fact>]
let ``CHR: 2KB レジスタは 8bit 全体を使う（value*2 が 256 バンクを跨いでも % で正規化）`` () =
    let cart = mkCart () // 256×1KB
    let s = Mapper33.write (Mapper33.initial Vertical) 0x8002us 200uy // 200*2=400 → 400%256=144
    let offs = Mapper33.chrBankOffsets s cart
    offs.[0] |> should equal (144 * 0x400)
    offs.[1] |> should equal (145 * 0x400)

[<Fact>]
let ``mirror: $8000 bit6=1 で Horizontal・0 で Vertical`` () =
    Mapper33.write (Mapper33.initial Vertical) 0x8000us 0x40uy
    |> Mapper33.mirrorMode
    |> should equal Horizontal

    Mapper33.write (Mapper33.initial Vertical) 0x8000us 0x00uy
    |> Mapper33.mirrorMode
    |> should equal Vertical

[<Fact>]
let ``mirror: power-on は header 値（最初の $8000 書き込みまで生きる）`` () =
    Mapper33.mirrorMode (Mapper33.initial Horizontal) |> should equal Horizontal
    Mapper33.mirrorMode (Mapper33.initial Vertical) |> should equal Vertical

[<Fact>]
let ``mirror: $8001 書き込みではミラーが変わらない（bit6 は PRG bank1 の一部でない）`` () =
    let s = Mapper33.write (Mapper33.initial Vertical) 0x8000us 0x40uy // H にしておく
    let s2 = Mapper33.write s 0x8001us 0x00uy // $8001 は PRG のみ
    Mapper33.mirrorMode s2 |> should equal Horizontal

[<Fact>]
let ``decode: addr&0xA003 ゆえ $9000 は $8000・$B002 は $A002 と同じレジスタ`` () =
    let cart = mkCart ()
    let viaMirror = Mapper33.write (Mapper33.initial Vertical) 0x9000us 7uy // → $8000 扱い
    Mapper33.cpuRead viaMirror cart 0x8000us |> should equal 7uy

    let chr = Mapper33.write (Mapper33.initial Vertical) 0xB002us 55uy // → $A002 扱い
    (Mapper33.chrBankOffsets chr cart).[6] |> should equal (55 * 0x400)

[<Fact>]
let ``decode: $C000 は mask で $8000 に落ちる（PRG bank0 として作用）`` () =
    // $C000 & 0xA003 = $8000
    let cart = mkCart ()
    let s = Mapper33.write (Mapper33.initial Vertical) 0xC000us 4uy
    Mapper33.cpuRead s cart 0x8000us |> should equal 4uy

[<Fact>]
let ``Mapper: mapper 33 は TaitoTc0190 として生成される`` () =
    let cart = mkCart ()

    match Mapper.create cart with
    | Some(TaitoTc0190 _) -> ()
    | other -> failwithf "mapper 33 が TaitoTc0190 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / mirror / 各 offsets が Mapper33 に委譲される`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value

    let st =
        Mapper.cpuWrite st cart 0x8000us 0x46uy // bank6 + mirror H
        |> fun s -> Mapper.cpuWrite s cart 0xA001us 77uy

    Mapper.cpuRead st cart 0x8000us |> should equal 6uy
    Mapper.currentMirror st cart |> should equal Horizontal
    (Mapper.prgBankOffsets st cart).[3] |> should equal (15 * 0x2000)
    (Mapper.chrBankOffsets st cart).[5] |> should equal (77 * 0x400)

[<Fact>]
let ``Mapper: work RAM は持たない（prgRamEnabled=false）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.prgRamEnabled st |> should equal false
