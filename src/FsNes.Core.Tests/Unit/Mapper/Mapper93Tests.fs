module FsNes.Core.Tests.Unit.Mapper.Mapper93Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// iNES mapper 93（Sunsoft-2 on Sunsoft-3R）。$8000-$FFFF がレジスタ [.PPP ...E]（E = CHR-RAM の有効）。
// 出典: NESdev INES_Mapper_093

/// PRG 128KB（16KB×8・各先頭=バンク番号）+ CHR-RAM
let private mkCart () =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 93
          PrgBanks = 8
          ChrBanks = 0 // CHR-RAM
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper93.State) cart =
    Mapper93.cpuRead s cart 0x8000us, Mapper93.cpuRead s cart 0xC000us

[<Fact>]
let ``$8000 が可変・$C000 は最終バンク固定（UxROM 同型）`` () =
    let cart = mkCart ()
    let s = Mapper93.write Mapper93.initial 0x50uy // PRG bank 5
    read2 s cart |> should equal (5uy, 7uy)

[<Fact>]
let ``$C000 は可変バンクを変えても最終固定`` () =
    let cart = mkCart ()

    for v in [ 0x00uy; 0x30uy; 0x70uy ] do
        let s = Mapper93.write Mapper93.initial v
        snd (read2 s cart) |> should equal 7uy

[<Fact>]
let ``power-on は $8000=bank0 / $C000=最終`` () =
    let cart = mkCart ()
    read2 Mapper93.initial cart |> should equal (0uy, 7uy)

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x10, 1)>]
[<InlineData(0x50, 5)>]
[<InlineData(0x70, 7)>]
let ``PRG バンクは bits6-4（(value>>4)&0x07）`` (value: int) (expected: int) =
    let cart = mkCart ()
    let s = Mapper93.write Mapper93.initial (byte value)
    fst (read2 s cart) |> should equal (byte expected)

[<Fact>]
let ``PRG: 下位ビット(E含む)と bit7 をバンク番号に巻き込まない`` () =
    let cart = mkCart ()

    Mapper93.write Mapper93.initial 0x5Fuy |> read2 <| cart
    |> fst
    |> should equal 5uy // 0x5F>>4&7=5

    Mapper93.write Mapper93.initial 0xD1uy |> read2 <| cart
    |> fst
    |> should equal 5uy // 0xD1>>4&7=5(bit7無視)

[<Fact>]
let ``PRG: バンク数を超える値は modulo wrap する`` () =
    // バンク数は PrgRom の長さから出る。4 バンクに bank7 で 7 % 4 = 3
    let cart =
        { mkCart () with
            PrgRom =
                let prg = Array.zeroCreate<byte> (4 * 0x4000)

                for b in 0..3 do
                    prg.[b * 0x4000] <- byte b

                prg }

    let s = Mapper93.write Mapper93.initial 0x70uy // PRG bank 7
    fst (read2 s cart) |> should equal 3uy

[<Theory>]
[<InlineData(0x01, true)>]
[<InlineData(0x00, false)>]
[<InlineData(0x51, true)>]
[<InlineData(0x50, false)>]
let ``E bit（bit0）が CHR enable を決める`` (value: int) (enabled: bool) =
    (Mapper93.write Mapper93.initial (byte value)).ChrEnabled
    |> should equal enabled

[<Fact>]
let ``power-on は CHR enable（normal）`` () =
    Mapper93.initial.ChrEnabled |> should equal true

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart ()

    for v in [ 0x00uy; 0x50uy; 0x71uy ] do
        let s = Mapper93.write Mapper93.initial v
        let offs = Mapper93.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper93.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``power-on の prgBankOffsets は $8000=bank0 / $C000=最終`` () =
    let cart = mkCart ()
    let offs = Mapper93.prgBankOffsets Mapper93.initial cart
    offs.[0] |> should equal 0 // $8000 可変窓（power-on bank0）
    offs.[2] |> should equal (7 * 0x4000) // $C000 最終固定

[<Fact>]
let ``Mapper: mapper 93 は Sunsoft2 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(Sunsoft2 _) -> ()
    | other -> failwithf "mapper 93 が Sunsoft2 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead が Mapper93 に委譲される`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x50uy
    Mapper.cpuRead st cart 0x8000us |> should equal 5uy // 可変窓
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy // 最終固定

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x60uy
    Mapper.cpuRead st cart 0x8000us |> should equal 6uy

[<Fact>]
let ``Mapper: CHR は CHR-RAM リニア 8KB（バンク切替なし）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x71uy

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart ())).Value |> should equal false

[<Fact>]
let ``Mapper: ミラーはヘッダ固定（89 と違い 1 画面制御なし）`` () =
    let cartV = mkCart ()
    let stV = Mapper.cpuWrite (Mapper.create cartV).Value cartV 0x8000us 0x71uy
    Mapper.currentMirror stV cartV |> should equal Vertical

    let cartH =
        { mkCart () with
            Header =
                { (mkCart ()).Header with
                    Mirror = Horizontal } }

    let stH = Mapper.cpuWrite (Mapper.create cartH).Value cartH 0x8000us 0x00uy
    Mapper.currentMirror stH cartH |> should equal Horizontal
