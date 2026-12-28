module FsNes.Core.Tests.Unit.Mapper.Mapper68Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// mapper 68（SUNSOFT-4）。PRG は 16KB・CHR は 1KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 68
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical // header の値。実際のミラーは $E000 から SetNtSources で決まる
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号
      ChrRom = Array.init chrSize (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``create は mapper 68 で Sunsoft4 を返す`` () =
    Mapper.create (mkCart (128 * 1024) (128 * 1024))
    |> should equal (Some(Sunsoft4 Mapper68.initial))

[<Fact>]
let ``PRG: $F000 bank が $8000-$BFFF 窓・$C000-$FFFF は固定最終`` () =
    let cart = mkCart (256 * 1024) (128 * 1024) // PRG 256KB = 16 の 16KB バンク（last=15）
    let st = Mapper.cpuWrite (Sunsoft4 Mapper68.initial) cart 0xF000us 3uy
    Mapper.cpuRead st cart 0x8000us |> should equal 3uy // 可変窓 → bank 3
    Mapper.cpuRead st cart 0xBFFFus |> should equal 3uy // 可変窓の末尾も同じ 16KB バンク
    Mapper.cpuRead st cart 0xC000us |> should equal 15uy // 固定最終
    Mapper.cpuRead st cart 0xFFFFus |> should equal 15uy

[<Fact>]
let ``PRG: 初期状態は $8000 が bank0・$C000 が最終`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 8 の 16KB バンク（last=7）
    let st = Sunsoft4 Mapper68.initial
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy

[<Fact>]
let ``PRG: bank は %numBank16 でクランプ`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 8 バンク
    let st = Mapper.cpuWrite (Sunsoft4 Mapper68.initial) cart 0xF000us 0x0Auy
    Mapper.cpuRead st cart 0x8000us |> should equal 2uy

[<Fact>]
let ``PRG: $F000 bit4 が WRAM enable`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    Mapper.prgRamEnabled (Sunsoft4 Mapper68.initial) |> should equal false // 初期 disable
    let st = Mapper.cpuWrite (Sunsoft4 Mapper68.initial) cart 0xF000us 0x10uy
    Mapper.prgRamEnabled st |> should equal true

[<Fact>]
let ``CHR: $8000-$B000 が 2KB×4（各 1KB×2 に展開）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st =
        (Sunsoft4 Mapper68.initial, [ 0x8000us, 2uy; 0x9000us, 4uy; 0xA000us, 6uy; 0xB000us, 8uy ])
        ||> List.fold (fun s (addr, v) -> Mapper.cpuWrite s cart addr v)

    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (2 * 0x800) // reg0=2KB bank2 → slot0(前半1KB)
    offs.[1] |> should equal (2 * 0x800 + 0x400) // slot1(後半1KB)
    offs.[2] |> should equal (4 * 0x800) // reg1=bank4 → slot2
    offs.[3] |> should equal (4 * 0x800 + 0x400)
    offs.[4] |> should equal (6 * 0x800) // reg2=bank6 → slot4
    offs.[6] |> should equal (8 * 0x800) // reg3=bank8 → slot6
    offs.[7] |> should equal (8 * 0x800 + 0x400)

// CIRAM の符号化: bank0 → -1 / bank1 → -2

// $E000 にミラーと CHR-NT の有効、$C000 / $D000 に NT のレジスタを書く
let private setup (cart: Cartridge) (e000: byte) (nt0: byte) (nt1: byte) : MapperState =
    (Sunsoft4 Mapper68.initial, [ 0xC000us, nt0; 0xD000us, nt1; 0xE000us, e000 ])
    ||> List.fold (fun s (addr, v) -> Mapper.cpuWrite s cart addr v)

[<Fact>]
let ``ntSources: CIRAM mode + Vertical → [ciram0,1,0,1]`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = setup cart 0x00uy 0uy 0uy // bit4=0 CIRAM / bits1-0=0 Vertical

    match st with
    | Sunsoft4 s -> Mapper68.ntSources s cart |> should equal [| -1; -2; -1; -2 |]
    | _ -> failwith "not Sunsoft4"

[<Fact>]
let ``ntSources: CIRAM mode + Horizontal → [ciram0,0,1,1]`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = setup cart 0x01uy 0uy 0uy // Horizontal

    match st with
    | Sunsoft4 s -> Mapper68.ntSources s cart |> should equal [| -1; -1; -2; -2 |]
    | _ -> failwith "not Sunsoft4"

[<Fact>]
let ``ntSources: CIRAM mode + ScreenA/ScreenB → 全 bank0 / 全 bank1`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    match setup cart 0x02uy 0uy 0uy with // ScreenA
    | Sunsoft4 s -> Mapper68.ntSources s cart |> should equal [| -1; -1; -1; -1 |]
    | _ -> failwith "not Sunsoft4"

    match setup cart 0x03uy 0uy 0uy with // ScreenB
    | Sunsoft4 s -> Mapper68.ntSources s cart |> should equal [| -2; -2; -2; -2 |]
    | _ -> failwith "not Sunsoft4"

[<Fact>]
let ``ntSources: CHR mode で NT reg の 1KB CHR-ROM offset を返す（D7 強制1込み）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // CHR 128KB = 128 の 1KB バンク
    // bit4=1 で CHR-NT 有効、Vertical。NT reg0=$05|0x80=133、reg1=$06|0x80=134
    let st = setup cart 0x10uy 0x05uy 0x06uy

    match st with
    | Sunsoft4 s ->
        // 133 % 128 = 5、134 % 128 = 6。Vertical=[reg0,reg1,reg0,reg1]。
        Mapper68.ntSources s cart
        |> should equal [| 5 * 0x400; 6 * 0x400; 5 * 0x400; 6 * 0x400 |]
    | _ -> failwith "not Sunsoft4"

[<Fact>]
let ``ntSources: NT reg は D7 が常に1（value|0x80）`` () =
    let cart = mkCart (128 * 1024) (256 * 1024) // CHR 256KB = 256 の 1KB バンク（0-255 全部見える）
    let st = setup cart 0x12uy 0x00uy 0x00uy

    match st with
    | Sunsoft4 s -> Mapper68.ntSources s cart |> Array.item 0 |> should equal (128 * 0x400)
    | _ -> failwith "not Sunsoft4"

[<Fact>]
let ``currentMirror は header 既定（実ミラーは SetNtSources 経路）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    Mapper.currentMirror (Sunsoft4 Mapper68.initial) cart |> should equal Vertical
