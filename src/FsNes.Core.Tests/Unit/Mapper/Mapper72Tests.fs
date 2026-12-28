module FsNes.Core.Tests.Unit.Mapper.Mapper72Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// iNES mapper 72（Jaleco JF-17）。bit7 / bit6 が 0→1 になった書き込みでだけ PRG / CHR のバンクを取り込む。
// bits5-4 は音声の µPD7756C で、実装しない。出典: NESdev INES_Mapper_072

/// PRG 128KB（16KB×8・各先頭=バンク番号）+ CHR-ROM 128KB（8KB×16）
let private mkCart () =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 72
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x2000))
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper72.State) cart =
    Mapper72.cpuRead s cart 0x8000us, Mapper72.cpuRead s cart 0xC000us

[<Fact>]
let ``PRG latch: bit7 の 0→1 edge でのみ取り込み・連続1では不変`` () =
    let cart = mkCart ()
    // bit7=1・前回 flag=false → PRG = 0x87&7 = 7
    let s1 = Mapper72.write Mapper72.initial 0x87uy
    fst (read2 s1 cart) |> should equal 7uy
    // 前回 flag=true なので取り込まない
    let s2 = Mapper72.write s1 0x82uy
    fst (read2 s2 cart) |> should equal 7uy
    // bit7=0 で flag を戻す
    let s3 = Mapper72.write s2 0x00uy
    fst (read2 s3 cart) |> should equal 7uy
    // PRG = 0x82&7 = 2
    let s4 = Mapper72.write s3 0x82uy
    fst (read2 s4 cart) |> should equal 2uy

[<Fact>]
let ``CHR latch: bit6 の 0→1 edge でのみ取り込み・連続1では不変`` () =
    // bit6=1・前回 flag=false → CHR = 0x45&0x0F = 5
    let s1 = Mapper72.write Mapper72.initial 0x45uy
    s1.ChrBank |> should equal 5
    // 前回 flag=true なので取り込まない
    let s2 = Mapper72.write s1 0x4Auy
    s2.ChrBank |> should equal 5
    // bit6=0 で flag を戻す
    let s3 = Mapper72.write s2 0x00uy
    // CHR = 0x4A&0x0F = 10
    let s4 = Mapper72.write s3 0x4Auy
    s4.ChrBank |> should equal 10

[<Fact>]
let ``enable なし（bit7/bit6=0）の書き込みはバンク不変`` () =
    let cart = mkCart ()
    let s1 = Mapper72.write Mapper72.initial 0x87uy // PRG=7
    let s2 = Mapper72.write s1 0x45uy // bit7=0 なので PRG はそのまま。CHR=5
    fst (read2 s2 cart) |> should equal 7uy // PRG 不変（0x45 は bit7=0）
    s2.ChrBank |> should equal 5

[<Fact>]
let ``bit7 と bit6 を同時に立てると PRG/CHR 両方取り込む`` () =
    let cart = mkCart ()
    let s = Mapper72.write Mapper72.initial 0xC6uy // bit7=1/bit6=1・前回両 false → PRG=0xC6&7=6 / CHR=0xC6&0x0F=6
    fst (read2 s cart) |> should equal 6uy
    s.ChrBank |> should equal 6

[<Fact>]
let ``PRG バンクは 3bit（value & 0x07・92 の 4bit と別）`` () =
    let cart = mkCart ()
    let s = Mapper72.write Mapper72.initial 0x8Fuy
    fst (read2 s cart) |> should equal 7uy

[<Fact>]
let ``CHR バンクは 4bit（value & 0x0F）`` () =
    let s = Mapper72.write Mapper72.initial 0x4Fuy // bit6=1・前回false → CHR = 0x4F & 0x0F = 15
    s.ChrBank |> should equal 15

[<Fact>]
let ``$8000 可変・$C000 最終固定（UxROM 同型）`` () =
    let cart = mkCart ()
    let s = Mapper72.write Mapper72.initial 0x85uy // PRG=5
    read2 s cart |> should equal (5uy, 7uy)

[<Fact>]
let ``power-on は PrgBank=0 / ChrBank=0 / flag=false / $C000=最終`` () =
    let cart = mkCart ()
    read2 Mapper72.initial cart |> should equal (0uy, 7uy)
    Mapper72.initial.ChrBank |> should equal 0
    Mapper72.initial.PrgFlag |> should equal false
    Mapper72.initial.ChrFlag |> should equal false

[<Fact>]
let ``PRG: バンク数を超える値は modulo wrap する`` () =
    let cart =
        { mkCart () with
            PrgRom =
                let prg = Array.zeroCreate<byte> (4 * 0x4000)

                for b in 0..3 do
                    prg.[b * 0x4000] <- byte b

                prg }

    let s = Mapper72.write Mapper72.initial 0x87uy // PRG bank 7 → 7 % 4 = 3
    fst (read2 s cart) |> should equal 3uy

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart ()

    for v in [ 0x80uy; 0x85uy; 0x87uy ] do
        let s = Mapper72.write Mapper72.initial v
        let offs = Mapper72.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper72.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``chrBankOffsets が選択 CHR 8KB バンクを 1KB×8 に割る`` () =
    let cart = mkCart ()
    let s = Mapper72.write Mapper72.initial 0x45uy // CHR bank 5
    let offs = Mapper72.chrBankOffsets s cart
    offs |> should equal (Array.init 8 (fun i -> 5 * 0x2000 + i * 0x400))

[<Fact>]
let ``Mapper: mapper 72 は JalecoJf17 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(JalecoJf17 _) -> ()
    | other -> failwithf "mapper 72 が JalecoJf17 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / CHR が Mapper72 に委譲される`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0xC5uy // PRG=5 / CHR=5

    Mapper.cpuRead st cart 0x8000us |> should equal 5uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy // 最終固定

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> 5 * 0x2000 + i * 0x400))

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x86uy
    Mapper.cpuRead st cart 0x8000us |> should equal 6uy

[<Fact>]
let ``Mapper: ミラーはヘッダ固定`` () =
    let cartV =
        { mkCart () with
            Header =
                { (mkCart ()).Header with
                    Mirror = Vertical } }

    let st = Mapper.cpuWrite (Mapper.create cartV).Value cartV 0x8000us 0xC0uy
    Mapper.currentMirror st cartV |> should equal Vertical

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart ())).Value |> should equal false
