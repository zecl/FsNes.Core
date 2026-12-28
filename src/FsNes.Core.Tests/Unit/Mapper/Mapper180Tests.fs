module FsNes.Core.Tests.Unit.Mapper.Mapper180Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// iNES mapper 180（UNROM reverse・Crazy Climber）。出典: NESdev INES_Mapper_180

/// PRG 128KB（16KB×8・各先頭=バンク番号）+ CHR-RAM。実 ROM と同じ 8 バンク
let private mkCart (mirror: NametableMirror) =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 180
          PrgBanks = 8
          ChrBanks = 0 // CHR-RAM
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private read2 (s: Mapper180.State) cart =
    Mapper180.cpuRead s cart 0x8000us, Mapper180.cpuRead s cart 0xC000us

[<Fact>]
let ``$8000 は先頭 bank0 固定・$C000 が可変（UxROM と逆）`` () =
    let cart = mkCart Vertical
    let s = Mapper180.write Mapper180.initial 0x05uy
    read2 s cart |> should equal (0uy, 5uy)

[<Fact>]
let ``$8000 は可変バンクを変えても常に bank0`` () =
    let cart = mkCart Vertical

    for v in [ 0x00uy; 0x03uy; 0x07uy ] do
        let s = Mapper180.write Mapper180.initial v
        fst (read2 s cart) |> should equal 0uy

[<Fact>]
let ``power-on は両窓とも bank0`` () =
    let cart = mkCart Vertical
    read2 Mapper180.initial cart |> should equal (0uy, 0uy)

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x01, 1)>]
[<InlineData(0x04, 4)>]
[<InlineData(0x07, 7)>]
let ``PRG バンクは下位3bit`` (value: int) (expected: int) =
    let cart = mkCart Vertical
    let s = Mapper180.write Mapper180.initial (byte value)
    snd (read2 s cart) |> should equal (byte expected)

[<Fact>]
let ``PRG: 上位ビットをバンク番号に巻き込まない（3bit マスク）`` () =
    let cart = mkCart Vertical
    let s = Mapper180.write Mapper180.initial 0x0Duy // 0x0D & 0x07 = 5
    snd (read2 s cart) |> should equal 5uy

[<Fact>]
let ``PRG: バンク数を超える値は modulo wrap する（非 2 冪 ROM 保険）`` () =
    // バンク数は PrgRom の長さから出るので、PrgRom だけを差し替える
    let cart =
        { mkCart Vertical with
            PrgRom =
                let prg = Array.zeroCreate<byte> (4 * 0x4000)

                for b in 0..3 do
                    prg.[b * 0x4000] <- byte b

                prg }

    let s = Mapper180.write Mapper180.initial 0x07uy
    snd (read2 s cart) |> should equal 3uy

[<Fact>]
let ``prgBankOffsets が cpuRead と一致する`` () =
    let cart = mkCart Vertical

    for v in [ 0x00uy; 0x05uy; 0x07uy ] do
        let s = Mapper180.write Mapper180.initial v
        let offs = Mapper180.prgBankOffsets s cart

        [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
        |> List.iteri (fun i addr -> Mapper180.cpuRead s cart addr |> should equal cart.PrgRom.[offs.[i]])

[<Fact>]
let ``power-on の prgBankOffsets も両窓 bank0`` () =
    let cart = mkCart Vertical
    let offs = Mapper180.prgBankOffsets Mapper180.initial cart
    offs.[0] |> should equal 0 // $8000 固定窓
    offs.[2] |> should equal 0 // $C000 可変窓（power-on 0）

[<Fact>]
let ``Mapper: mapper 180 は Uxrom180 として生成される`` () =
    match Mapper.create (mkCart Vertical) with
    | Some(Uxrom180 _) -> ()
    | other -> failwithf "mapper 180 が Uxrom180 に解決されない: %A" other

[<Fact>]
let ``Mapper: cpuWrite→cpuRead が Mapper180 に委譲される`` () =
    let cart = mkCart Vertical
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x05uy
    Mapper.cpuRead st cart 0xC000us |> should equal 5uy // 可変窓
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy // bank0 固定窓

[<Fact>]
let ``Mapper: レジスタは $8000-$FFFF 全域（$FFFF 書込も効く）`` () =
    let cart = mkCart Vertical
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0xFFFFus 0x06uy
    Mapper.cpuRead st cart 0xC000us |> should equal 6uy

[<Fact>]
let ``Mapper: CHR は CHR-RAM リニア 8KB（バンク切替なし）`` () =
    let cart = mkCart Vertical
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x07uy

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> i * 0x400))

[<Fact>]
let ``Mapper: PRG-RAM は持たない`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart Vertical)).Value
    |> should equal false

[<Fact>]
let ``Mapper: ミラーはヘッダ固定（レジスタ書込で変わらない）`` () =
    let cartV = mkCart Vertical
    let stV = Mapper.cpuWrite (Mapper.create cartV).Value cartV 0x8000us 0xC0uy
    Mapper.currentMirror stV cartV |> should equal Vertical

    let cartH = mkCart Horizontal
    let stH = Mapper.cpuWrite (Mapper.create cartH).Value cartH 0x8000us 0x00uy
    Mapper.currentMirror stH cartH |> should equal Horizontal
