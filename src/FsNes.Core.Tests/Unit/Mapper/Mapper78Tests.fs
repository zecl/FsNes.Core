module FsNes.Core.Tests.Unit.Mapper.Mapper78Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// iNES mapper 78（Jaleco JF-16）。$8000-$FFFF がレジスタ [CCCC MPPP]（M=1 で縦、0 で横）。ヘッダの 4 画面の bit は無視する。
// 出典: NESdev INES_Mapper_078

/// PRG 128KB（16KB×8・各先頭=バンク番号）+ CHR-ROM 128KB（8KB×16）
let private mkCart (mirror: NametableMirror) =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 78
          PrgBanks = 8
          ChrBanks = 16
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x2000)) // 各 8KB CHR バンク=番号
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper78.State) cart =
    Mapper78.cpuRead s cart 0x8000us, Mapper78.cpuRead s cart 0xC000us

[<Fact>]
let ``$8000 が可変・$C000 は最終バンク固定（UxROM 同型）`` () =
    let cart = mkCart Horizontal
    let s = Mapper78.write (Mapper78.initial Horizontal) 0x05uy // PRG bank 5
    read2 s cart |> should equal (5uy, 7uy)

[<Fact>]
let ``power-on は $8000=bank0 / $C000=最終・CHR=0・ミラー=header`` () =
    let cart = mkCart Horizontal
    let s = Mapper78.initial Horizontal
    read2 s cart |> should equal (0uy, 7uy)
    s.ChrBank |> should equal 0
    Mapper78.mirrorMode s |> should equal Horizontal

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x01, 1)>]
[<InlineData(0x05, 5)>]
[<InlineData(0x07, 7)>]
let ``PRG バンクは bits2-0（value & 0x07）`` (value: int) (expected: int) =
    let cart = mkCart Horizontal
    let s = Mapper78.write (Mapper78.initial Horizontal) (byte value)
    fst (read2 s cart) |> should equal (byte expected)

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x10, 1)>]
[<InlineData(0x50, 5)>]
[<InlineData(0xF0, 15)>]
let ``CHR バンクは bits7-4（(value>>4) & 0x0F）`` (value: int) (expected: int) =
    let s = Mapper78.write (Mapper78.initial Horizontal) (byte value)
    s.ChrBank |> should equal expected

[<Fact>]
let ``PRG(bits2-0) / CHR(bits7-4) / ミラー(bit3) が互いに独立`` () =
    let s1 = Mapper78.write (Mapper78.initial Horizontal) 0x51uy
    fst (read2 (s1) (mkCart Horizontal)) |> should equal 1uy
    s1.ChrBank |> should equal 5
    Mapper78.mirrorMode s1 |> should equal Horizontal
    let s2 = Mapper78.write (Mapper78.initial Horizontal) 0x58uy
    fst (read2 (s2) (mkCart Horizontal)) |> should equal 0uy
    s2.ChrBank |> should equal 5
    Mapper78.mirrorMode s2 |> should equal Vertical

[<Theory>]
[<InlineData(0x00)>]
[<InlineData(0x07)>]
[<InlineData(0xF7)>]
let ``mirror: bit3=0 は Horizontal`` (value: int) =
    Mapper78.write (Mapper78.initial Vertical) (byte value)
    |> Mapper78.mirrorMode
    |> should equal Horizontal

[<Theory>]
[<InlineData(0x08)>]
[<InlineData(0x0F)>]
[<InlineData(0xF8)>]
let ``mirror: bit3=1 は Vertical`` (value: int) =
    Mapper78.write (Mapper78.initial Horizontal) (byte value)
    |> Mapper78.mirrorMode
    |> should equal Vertical

[<Fact>]
let ``PRG: バンク数を超える値は modulo wrap する`` () =
    let cart =
        { mkCart Horizontal with
            PrgRom =
                let prg = Array.zeroCreate<byte> (4 * 0x4000)

                for b in 0..3 do
                    prg.[b * 0x4000] <- byte b

                prg }

    let s = Mapper78.write (Mapper78.initial Horizontal) 0x07uy // PRG bank 7 → 7 % 4 = 3
    fst (read2 s cart) |> should equal 3uy

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart Horizontal

    for v in [ 0x00uy; 0x05uy; 0x57uy ] do
        let s = Mapper78.write (Mapper78.initial Horizontal) v
        let offs = Mapper78.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper78.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``power-on の prgBankOffsets は $8000=bank0 / $C000=最終`` () =
    let cart = mkCart Horizontal
    let offs = Mapper78.prgBankOffsets (Mapper78.initial Horizontal) cart
    offs.[0] |> should equal 0
    offs.[2] |> should equal (7 * 0x4000)

[<Fact>]
let ``chrBankOffsets が選択 CHR 8KB バンクを 1KB×8 に割る`` () =
    let cart = mkCart Horizontal
    let s = Mapper78.write (Mapper78.initial Horizontal) 0x50uy // CHR bank 5
    let offs = Mapper78.chrBankOffsets s cart
    offs |> should equal (Array.init 8 (fun i -> 5 * 0x2000 + i * 0x400))

[<Fact>]
let ``Mapper: mapper 78 は JalecoJf16 として生成される`` () =
    match Mapper.create (mkCart Horizontal) with
    | Some(JalecoJf16 _) -> ()
    | other -> failwithf "mapper 78 が JalecoJf16 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead / CHR / mirror が Mapper78 に委譲される`` () =
    let cart = mkCart Horizontal
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x58uy // PRG0 / CHR5 / V

    Mapper.cpuRead st cart 0x8000us |> should equal 0uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy // 最終固定

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> 5 * 0x2000 + i * 0x400))

    Mapper.currentMirror st cart |> should equal Vertical

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart Horizontal
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x06uy
    Mapper.cpuRead st cart 0x8000us |> should equal 6uy

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart Horizontal)).Value
    |> should equal false

let private mkCartSub (sub: int option) =
    let cart = mkCart Vertical

    { cart with
        Header = { cart.Header with Submapper = sub } }

[<Fact>]
let ``submapper 1: 電源を入れた直後は 1 画面の A`` () =
    let cart = mkCartSub (Some 1)

    Mapper.currentMirror (Mapper.create cart).Value cart
    |> should equal SingleScreenLower

[<Fact>]
let ``submapper 1: bit3 が 0 なら 1 画面の A、1 なら B`` () =
    let cart = mkCartSub (Some 1)

    [ 0x00uy; 0xF7uy; 0x08uy; 0xFFuy ]
    |> List.map (fun v -> Mapper.currentMirror (Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us v) cart)
    |> should equal [ SingleScreenLower; SingleScreenLower; SingleScreenUpper; SingleScreenUpper ]

[<Fact>]
let ``submapper 1: PRG と CHR の bit は submapper 3 と同じ`` () =
    let one = mkCartSub (Some 1)
    let three = mkCartSub (Some 3)

    for v in 0..255 do
        let a = Mapper.cpuWrite (Mapper.create one).Value one 0x8000us (byte v)
        let b = Mapper.cpuWrite (Mapper.create three).Value three 0x8000us (byte v)

        Mapper.cpuRead a one 0x8000us |> should equal (Mapper.cpuRead b three 0x8000us)

        Mapper.chrBankOffsets a one |> should equal (Mapper.chrBankOffsets b three)

[<Fact>]
let ``submapper 1: 縦か横で残っている古いセーブも、次の書き込みで 1 画面になる`` () =
    let cart = mkCartSub (Some 1)

    let old =
        JalecoJf16
            { PrgBank = 0
              ChrBank = 0
              Mirror = Vertical }

    Mapper.currentMirror (Mapper.cpuWrite old cart 0x8000us 0x08uy) cart
    |> should equal SingleScreenUpper

[<Fact>]
let ``submapper が 1 でなければ bit3 は横と縦の切り替え`` () =
    for sub in [ None; Some 0; Some 2; Some 3 ] do
        let cart = mkCartSub sub

        [ 0x00uy; 0x08uy ]
        |> List.map (fun v -> Mapper.currentMirror (Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us v) cart)
        |> should equal [ Horizontal; Vertical ]
