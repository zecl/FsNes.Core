module FsNes.Core.Tests.Unit.Mapper.Mapper87Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Jaleco / Konami JFxx（mapper 87）。$6000-$7FFF 全域が 1 本のレジスタ [xxxx xxLH]。出典: NESdev INES_Mapper_087

/// PRG 32KB（各 8KB 先頭=バンク番号）+ CHR 32KB（各 1KB 先頭=番号）。
/// 実 ROM の CHR 16KB では bank 2 / 3 が折り返して入れ替えの誤りを見逃すので、4 バンクにする
let private mkCart () =
    let prg = Array.zeroCreate<byte> (4 * 0x2000) // 32KB

    for b in 0..3 do
        prg.[b * 0x2000] <- byte b

    let chr = Array.zeroCreate<byte> (32 * 0x400) // 32KB = 4×8KB

    for b in 0..31 do
        chr.[b * 0x400] <- byte b

    { Header =
        { Mapper = 87
          PrgBanks = 2 // 2×16KB=32KB
          ChrBanks = 4 // 4×8KB=32KB
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate<byte> 0 }

/// 選択中の CHR 8KB バンク番号（スロット0 の 1KB マーカー = bank*8）。
let private chrBankOf (s: Mapper87.State) cart =
    (Mapper87.chrBankOffsets s cart).[0] / 0x2000

[<Theory>]
[<InlineData(0x00, 0)>] // LH=00 → bank0
[<InlineData(0x01, 2)>] // H=1 → bank2
[<InlineData(0x02, 1)>] // L=1 → bank1
[<InlineData(0x03, 3)>] // 両方 → bank3
let ``CHR バンク番号は値の bit0/bit1 が入れ替わる`` (value: int) (expected: int) =
    let cart = mkCart ()
    let s = Mapper87.write Mapper87.initial (byte value)
    chrBankOf s cart |> should equal expected

[<Fact>]
let ``bit2 以上は無視される（バンクは 2bit のみ）`` () =
    let cart = mkCart ()

    for hi in [ 0x00; 0x04; 0x40; 0xFC ] do
        let s = Mapper87.write Mapper87.initial (byte (hi ||| 0x01))
        chrBankOf s cart |> should equal 2 // 下位2bit だけが効き続ける

[<Fact>]
let ``power-on は bank0`` () =
    let cart = mkCart ()
    chrBankOf Mapper87.initial cart |> should equal 0

[<Fact>]
let ``直前の値は残らない（レジスタは毎回上書き）`` () =
    let cart = mkCart ()

    let s =
        Mapper87.write Mapper87.initial 0x03uy // bank3
        |> fun s -> Mapper87.write s 0x00uy // bank0 へ戻る

    chrBankOf s cart |> should equal 0

[<Fact>]
let ``CHR: 選択 8KB バンクが 1KB×8 の連続スロットへ展開される`` () =
    let cart = mkCart ()
    let s = Mapper87.write Mapper87.initial 0x01uy // → bank2

    Mapper87.chrBankOffsets s cart
    |> should equal (Array.init 8 (fun i -> 2 * 0x2000 + i * 0x400))

[<Fact>]
let ``CHR: バンク数が足りない ROM では % 正規化される`` () =
    let cart = mkCart ()

    let small =
        { cart with
            ChrRom = Array.sub cart.ChrRom 0 (16 * 0x400) } // 16KB=2 バンク

    chrBankOf (Mapper87.write Mapper87.initial 0x01uy) small |> should equal 0 // bank2 % 2
    chrBankOf (Mapper87.write Mapper87.initial 0x03uy) small |> should equal 1 // bank3 % 2

[<Fact>]
let ``PRG: 32KB がリニアに固定される（切替レジスタ無し）`` () =
    let cart = mkCart ()
    Mapper87.cpuRead cart 0x8000us |> should equal 0uy
    Mapper87.cpuRead cart 0xA000us |> should equal 1uy
    Mapper87.cpuRead cart 0xC000us |> should equal 2uy
    Mapper87.cpuRead cart 0xE000us |> should equal 3uy

[<Fact>]
let ``PRG: 16KB ROM は $C000-$FFFF にミラーする（シティコネクション相当）`` () =
    let cart = mkCart ()

    let half =
        { cart with
            PrgRom = Array.sub cart.PrgRom 0 (16 * 1024) }

    Mapper87.cpuRead half 0x8000us |> should equal 0uy
    Mapper87.cpuRead half 0xC000us |> should equal 0uy // $8000 と同じ内容
    Mapper87.cpuRead half 0xE000us |> should equal 1uy

[<Fact>]
let ``PRG: CHR バンクを切り替えても PRG は動かない`` () =
    let cart = mkCart ()
    let s = Mapper87.write Mapper87.initial 0x03uy

    Mapper87.prgBankOffsets cart
    |> should equal (Array.init 4 (fun w -> w * 0x2000))

    Mapper87.cpuRead cart 0x8000us |> should equal 0uy
    chrBankOf s cart |> should equal 3 // CHR 側は確かに動いている

[<Fact>]
let ``Mapper: mapper 87 は JalecoJfxx として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(JalecoJfxx _) -> ()
    | other -> failwithf "mapper 87 が JalecoJfxx に解決されない: %A" other

[<Fact>]
let ``Mapper: mirror は header hardwired（solder pad・制御レジスタ無し）`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    Mapper.currentMirror st cart |> should equal Horizontal

    let vcart =
        { cart with
            Header = { cart.Header with Mirror = Vertical } }

    Mapper.currentMirror (Mapper.create vcart).Value vcart |> should equal Vertical

[<Fact>]
let ``Mapper: work RAM は持たない（レジスタ帯が $6000-$7FFF を占有）`` () =
    let st = (Mapper.create (mkCart ())).Value
    Mapper.prgRamEnabled st |> should equal false

[<Fact>]
let ``Mapper: $8000 以降への書き込みでは banking が変わらない`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x8000us 0x03uy

    match st2 with
    | JalecoJfxx s -> chrBankOf s cart |> should equal 0
    | other -> failwithf "case が変わった: %A" other

[<Fact>]
let ``Mapper: chrBankOffsets が Mapper87 に委譲される`` () =
    let cart = mkCart ()
    let st = (Mapper.create cart).Value

    match Mapper.applyRegBand6000Write st 0x6000us 0x01uy with
    | ValueSome st' -> (Mapper.chrBankOffsets st' cart).[0] |> should equal (2 * 0x2000)
    | ValueNone -> failwith "87 が $6000 帯 seam を通らない"
