module FsNes.Core.Tests.Unit.Mapper.Mapper32Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Irem G-101（mapper 32）。PRG mode で $8000 と $C000 の窓の可変と固定が入れ替わる。出典: NESdev INES_Mapper_032

/// PRG 128KB・CHR 128KB。各 8KB PRG バンクと各 1KB CHR バンクの先頭にバンク番号を置く
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (128 * 0x400)

    for b in 0..127 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 32
          PrgBanks = 8 // 8×16KB=128KB
          ChrBanks = 16 // 16×8KB=128KB
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

let private read4 (s: Mapper32.State) cart =
    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ] |> List.map (Mapper32.cpuRead s cart)

[<Fact>]
let ``mode0: [reg0][reg1][最終-1 固定][最終 固定]`` () =
    let cart = mkCart () // 16 バンク

    let s =
        Mapper32.initial Vertical
        |> fun s -> Mapper32.write s 0x8000us 3uy
        |> fun s -> Mapper32.write s 0xA000us 5uy

    read4 s cart |> should equal [ 3uy; 5uy; 14uy; 15uy ]

[<Fact>]
let ``power-on は mode0・reg=0`` () =
    let cart = mkCart ()
    read4 (Mapper32.initial Vertical) cart |> should equal [ 0uy; 0uy; 14uy; 15uy ]

[<Fact>]
let ``mode1: reg0 が $8000 から $C000 へ移り $8000 が固定になる`` () =
    let cart = mkCart ()

    let s =
        Mapper32.initial Vertical
        |> fun s -> Mapper32.write s 0x8000us 3uy
        |> fun s -> Mapper32.write s 0xA000us 5uy
        |> fun s -> Mapper32.write s 0x9000us 0x02uy // bit1=1 → mode1

    read4 s cart |> should equal [ 14uy; 5uy; 3uy; 15uy ]

[<Fact>]
let ``mode は行き来できる（mode1→mode0 で元の配置に戻る）`` () =
    let cart = mkCart ()

    let s =
        Mapper32.initial Vertical
        |> fun s -> Mapper32.write s 0x8000us 7uy
        |> fun s -> Mapper32.write s 0x9000us 0x02uy // mode1

    read4 s cart |> should equal [ 14uy; 0uy; 7uy; 15uy ]

    let back = Mapper32.write s 0x9000us 0x00uy // mode0 へ戻す
    read4 back cart |> should equal [ 7uy; 0uy; 14uy; 15uy ]

[<Fact>]
let ``mode 切替後に reg0 を書いても新しい窓に効く`` () =
    let cart = mkCart ()

    let s =
        Mapper32.initial Vertical
        |> fun s -> Mapper32.write s 0x9000us 0x02uy // mode1 に先に切替
        |> fun s -> Mapper32.write s 0x8000us 9uy // reg0 は $C000 窓を動かす

    read4 s cart |> should equal [ 14uy; 0uy; 9uy; 15uy ]

[<Fact>]
let ``$A000(reg1)は mode に関係なく常に $A000 窓`` () =
    let cart = mkCart ()

    let m0 = Mapper32.write (Mapper32.initial Vertical) 0xA000us 6uy
    (read4 m0 cart).[1] |> should equal 6uy

    let m1 = Mapper32.write m0 0x9000us 0x02uy
    (read4 m1 cart).[1] |> should equal 6uy

[<Fact>]
let ``PRG bank select は下位5bit（上位ビットを巻き込まない）`` () =
    let cart = mkCart ()
    let s = Mapper32.write (Mapper32.initial Vertical) 0x8000us 0xE3uy // 上位3bit 立て + bank3
    (read4 s cart).[0] |> should equal 3uy

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する（mode0/mode1 とも）`` () =
    let cart = mkCart ()

    for modeVal in [ 0x00uy; 0x02uy ] do
        let s =
            Mapper32.initial Vertical
            |> fun s -> Mapper32.write s 0x8000us 4uy
            |> fun s -> Mapper32.write s 0xA000us 9uy
            |> fun s -> Mapper32.write s 0x9000us modeVal

        let offs = Mapper32.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper32.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``CHR: $B000-$B007 が 1KB バンク 8 枚`` () =
    let cart = mkCart ()

    let s =
        [ 0..7 ]
        |> List.fold (fun s i -> Mapper32.write s (uint16 (0xB000 + i)) (byte (100 + i))) (Mapper32.initial Vertical)

    Mapper32.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> (100 + i) * 0x400))

[<Fact>]
let ``CHR: $B008 以降は低3bit へ畳まれる（addr&0x07）`` () =
    let cart = mkCart ()
    let s = Mapper32.write (Mapper32.initial Vertical) 0xB00Aus 55uy // → index 2
    (Mapper32.chrBankOffsets s cart).[2] |> should equal (55 * 0x400)

[<Fact>]
let ``mirror: $9000 bit0=1 で Horizontal・0 で Vertical`` () =
    Mapper32.write (Mapper32.initial Vertical) 0x9000us 0x01uy
    |> Mapper32.mirrorMode
    |> should equal Horizontal

    Mapper32.write (Mapper32.initial Horizontal) 0x9000us 0x00uy
    |> Mapper32.mirrorMode
    |> should equal Vertical

[<Fact>]
let ``mirror: power-on は header 値`` () =
    Mapper32.mirrorMode (Mapper32.initial Horizontal) |> should equal Horizontal
    Mapper32.mirrorMode (Mapper32.initial Vertical) |> should equal Vertical

[<Fact>]
let ``$9000 は mirror と mode を同時に設定する（片方が他方を潰さない）`` () =
    let cart = mkCart ()
    let s = Mapper32.write (Mapper32.initial Vertical) 0x9000us 0x03uy // bit0=1(H) + bit1=1(mode1)
    Mapper32.mirrorMode s |> should equal Horizontal
    (read4 s cart).[0] |> should equal 14uy // mode1 ゆえ $8000 は固定窓

[<Fact>]
let ``decode=addr&0xF000 ゆえ $8FFF は $8000 と同じレジスタ`` () =
    let cart = mkCart ()
    let s = Mapper32.write (Mapper32.initial Vertical) 0x8FFFus 6uy
    (read4 s cart).[0] |> should equal 6uy

[<Fact>]
let ``$C000-$FFFF への書き込みは banking を変えない（レジスタ無し）`` () =
    let cart = mkCart ()
    let s = Mapper32.write (Mapper32.initial Vertical) 0x8000us 3uy
    let s2 = Mapper32.write s 0xC000us 0xFFuy
    read4 s2 cart |> should equal (read4 s cart)

[<Fact>]
let ``Mapper: mapper 32 は IremG101 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(IremG101 _) -> ()
    | other -> failwithf "mapper 32 が IremG101 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / mirror / offsets が Mapper32 に委譲される`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value

    let st =
        Mapper.cpuWrite st cart 0x8000us 4uy
        |> fun s -> Mapper.cpuWrite s cart 0x9000us 0x03uy // H + mode1
        |> fun s -> Mapper.cpuWrite s cart 0xB003us 77uy

    Mapper.cpuRead st cart 0xC000us |> should equal 4uy // mode1 ゆえ reg0 は $C000
    Mapper.currentMirror st cart |> should equal Horizontal
    (Mapper.chrBankOffsets st cart).[3] |> should equal (77 * 0x400)

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    let st = (Mapper.create (mkCart ())).Value
    Mapper.prgRamEnabled st |> should equal false
