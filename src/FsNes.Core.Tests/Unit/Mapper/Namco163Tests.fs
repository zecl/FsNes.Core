module FsNes.Core.Tests.Unit.Mapper.Namco163Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// Namco 163（mapper 19）。PRG 256KB・CHR 256KB で、全バイトを自分のバンク番号で埋める。出典: NESdev INES_Mapper_019
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 19
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000)) // 各 8KB バンクを番号で埋める
      ChrRom = Array.init chrSize (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンクを番号で埋める
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``CHR: $8000/$8800 が slot0/1 を選ぶ`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)

    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0x8000us 5uy // slot0 = bank5
        |> fun s -> Namco163.write s 0x8800us 7uy // slot1 = bank7

    let offs = Namco163.chrBankOffsets st cart
    offs.Length |> should equal 8
    offs.[0] |> should equal (5 * 0x400) // slot0 → bank5
    offs.[1] |> should equal (7 * 0x400) // slot1 → bank7

[<Fact>]
let ``CHR: $B800 が slot7 を選ぶ`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)
    let st = Namco163.write Namco163.initial 0xB800us 9uy // slot7 = bank9
    let offs = Namco163.chrBankOffsets st cart
    offs.[7] |> should equal (9 * 0x400)

[<Fact>]
let ``CHR: バンクは 1KB バンク数でクランプ`` () =
    let cart = mkCart (256 * 1024) (32 * 1024) // CHR 32KB = 32 の 1KB バンク
    let st = Namco163.write Namco163.initial 0x8000us 40uy // 40 % 32 = 8
    let offs = Namco163.chrBankOffsets st cart
    offs.[0] |> should equal (8 * 0x400)

[<Fact>]
let ``PRG: $E000→$8000窓 / $E800→$A000窓 / $F000→$C000窓`` () =
    let cart = mkCart (256 * 1024) (256 * 1024) // 32 の 8KB バンク

    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0xE000us 3uy // $8000 窓 = bank3
        |> fun s -> Namco163.write s 0xE800us 5uy // $A000 窓 = bank5
        |> fun s -> Namco163.write s 0xF000us 7uy // $C000 窓 = bank7

    Namco163.cpuRead st cart 0x8000us |> should equal 3uy
    Namco163.cpuRead st cart 0xA000us |> should equal 5uy
    Namco163.cpuRead st cart 0xC000us |> should equal 7uy

[<Fact>]
let ``PRG: $E000-$FFFF は固定最終バンク`` () =
    let cart = mkCart (256 * 1024) (256 * 1024) // last = 31
    let st = Namco163.write Namco163.initial 0xE000us 3uy
    Namco163.cpuRead st cart 0xE000us |> should equal 31uy // last

[<Fact>]
let ``PRG: bits0-5 のみ採用（bit6/7 は無視）`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)
    let st = Namco163.write Namco163.initial 0xE000us 0xC3uy
    Namco163.cpuRead st cart 0x8000us |> should equal 3uy

[<Fact>]
let ``PRG: バンクは 8KB バンク数でクランプ`` () =
    let cart = mkCart (256 * 1024) (256 * 1024) // 32 バンク
    let st = Namco163.write Namco163.initial 0xE000us 40uy // 40 & 0x3F = 40 → 40 % 32 = 8
    Namco163.cpuRead st cart 0x8000us |> should equal 8uy

[<Fact>]
let ``NT: $C000-$D800 は NT slot 0-3 を格納する`` () =
    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0xC000us 0xE0uy // NT slot0
        |> fun s -> Namco163.write s 0xC800us 0xE1uy // NT slot1
        |> fun s -> Namco163.write s 0xD000us 0x10uy // NT slot2
        |> fun s -> Namco163.write s 0xD800us 0x11uy // NT slot3

    st.Nt |> should equal [| 0xE0uy; 0xE1uy; 0x10uy; 0x11uy |]

// 符号化: CHR-ROM は 0 以上の byte offset（bank1k*0x400）、CIRAM は -(bank+1)

[<Fact>]
let ``ntSources: 値$00-$DF は CHR-ROM 1KB offset（非負）`` () =
    let cart = mkCart (256 * 1024) (256 * 1024) // CHR 256 の 1KB バンク

    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0xC000us 5uy // slot0 = CHR bank5
        |> fun s -> Namco163.write s 0xC800us 0xDFuy // slot1 = CHR bank223（境界 $DF）

    let src = Namco163.ntSources st cart
    src.[0] |> should equal (5 * 0x400)
    src.[1] |> should equal (0xDF * 0x400)

[<Fact>]
let ``ntSources: 値$E0-$FF は CIRAM bank（負・bit0で0/1）`` () =
    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0xC000us 0xE0uy // even → bank0 → -1
        |> fun s -> Namco163.write s 0xC800us 0xE1uy // odd → bank1 → -2
        |> fun s -> Namco163.write s 0xD000us 0xFEuy // even → bank0 → -1
        |> fun s -> Namco163.write s 0xD800us 0xFFuy // odd → bank1 → -2

    let src = Namco163.ntSources st (mkCart (256 * 1024) (256 * 1024))
    src |> should equal [| -1; -2; -1; -2 |]

[<Fact>]
let ``ntSources: CHR-ROM bank は 1KB バンク数でクランプ`` () =
    let cart = mkCart (256 * 1024) (32 * 1024) // CHR 32KB = 32 の 1KB バンク
    let st = Namco163.write Namco163.initial 0xC000us 40uy // 40 % 32 = 8
    (Namco163.ntSources st cart).[0] |> should equal (8 * 0x400)

[<Fact>]
let ``prgBankOffsets: 4窓が cpuRead と整合`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)

    let st =
        Namco163.initial
        |> fun s -> Namco163.write s 0xE000us 3uy
        |> fun s -> Namco163.write s 0xE800us 5uy
        |> fun s -> Namco163.write s 0xF000us 7uy

    let offs = Namco163.prgBankOffsets st cart
    offs.Length |> should equal 4
    offs.[0] |> should equal (3 * 0x2000)
    offs.[1] |> should equal (5 * 0x2000)
    offs.[2] |> should equal (7 * 0x2000)
    offs.[3] |> should equal (31 * 0x2000) // last

[<Fact>]
let ``Namco163: Mapper.create(19) は Namco163 case を返す`` () =
    match Mapper.create (mkCart (256 * 1024) (256 * 1024)) with
    | Some(Namco163 _) -> ()
    | other -> failwithf "expected Namco163, got %A" other

[<Fact>]
let ``Namco163: dispatch 経由の banking が pure 関数と一致`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)

    let st =
        Mapper.create cart
        |> Option.get
        |> fun s -> Mapper.cpuWrite s cart 0xE000us 3uy
        |> fun s -> Mapper.cpuWrite s cart 0x8000us 5uy

    Mapper.cpuRead st cart 0x8000us |> should equal 3uy // PRG $8000 窓 = bank3
    (Mapper.chrBankOffsets st cart).[0] |> should equal (5 * 0x400) // CHR slot0 = bank5

[<Fact>]
let ``Namco163: mirror は header 固定 / work RAM 有り`` () =
    let cart = mkCart (256 * 1024) (256 * 1024)
    let st = Mapper.create cart |> Option.get
    Mapper.currentMirror st cart |> should equal Horizontal // header 固定
    Mapper.prgRamEnabled st |> should equal true // $6000-$7FFF の work RAM
