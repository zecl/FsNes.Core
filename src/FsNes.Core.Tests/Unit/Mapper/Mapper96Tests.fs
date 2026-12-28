module FsNes.Core.Tests.Unit.Mapper.Mapper96Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// BANDAI-OEKAKIDS(96・おえかキッズ)。出典: NESdev INES_Mapper_096。

/// PRG 128KB（32KB x4・各先頭=バンク番号）+ CHR-RAM。
let private mkCart () =
    { Header =
        { Mapper = 96
          PrgBanks = 8
          ChrBanks = 0
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (4 * 0x8000) (fun i -> if i % 0x8000 = 0 then byte (i / 0x8000) else 0uy)
      ChrRom = [||]
      PrgRam = Array.zeroCreate 0 }

let private unitOf (m: MapperState) =
    match m with
    | OekaKids u -> u
    | other -> failwithf "mapper 96 が OekaKids に解決されない: %A" other

let private create () =
    unitOf (Mapper.create (mkCart ())).Value

/// $0000-$0FFF と $1000-$1FFF の先頭スロットが指す 4KB バンク番号。
let private banks (s: Mapper96.State) =
    let o = Mapper96.chrBankOffsets s
    o.[0] / 0x1000, o.[4] / 0x1000

[<Fact>]
let ``mapper 96 は OekaKids として生成され、初期は PRG 0・CHR 0 / 3`` () =
    banks (create ()).State |> should equal (0, 3)

[<Fact>]
let ``書き込みの bit0-1 が PRG 32KB、bit2 が外側の CHR を選ぶ`` () =
    let cart = mkCart ()
    let s = Mapper96.write Mapper96.initial 0x06uy // PRG 2・外側 4

    Mapper96.cpuRead s cart 0x8000us |> should equal 2uy
    banks s |> should equal (4, 7) // $0000 = 外側|内側 0 / $1000 = 外側|3

[<Fact>]
let ``PPU アドレスが $0xxx から $2xxx に入ると、bit8-9 で内側のバンクが替わる`` () =
    let s = Mapper96.notifyAddress Mapper96.initial 0x0123us
    let s = Mapper96.notifyAddress s 0x2200us

    s.InnerChr |> should equal 2
    banks s |> should equal (2, 3)

[<Fact>]
let ``$2xxx の中の移り（ネームテーブルから属性テーブル）では替わらない`` () =
    let s = Mapper96.notifyAddress Mapper96.initial 0x0000us
    let s = Mapper96.notifyAddress s 0x2100us // 入った＝1
    let s = Mapper96.notifyAddress s 0x23C0us // 属性の bit8-9 は 11 だが、入ってはいない

    s.InnerChr |> should equal 1

[<Fact>]
let ``$3xxx から $2xxx に入っても替わる`` () =
    let s = Mapper96.notifyAddress Mapper96.initial 0x3F00us
    let s = Mapper96.notifyAddress s 0x2300us

    s.InnerChr |> should equal 3

[<Fact>]
let ``描画の 1 ラインは、直前が $2xxx でも必ず取り込む`` () =
    // 描画中はネームテーブルとパターンの読みが交互に来るので、毎回「入った」になる
    let s = Mapper96.notifyAddress Mapper96.initial 0x0000us
    let s = Mapper96.notifyAddress s 0x2000us // CPU が $2xxx に置いたまま
    let s = Mapper96.notifyRenderLine s 0x2240us // 行 18 → bit8-9 = 2

    s.InnerChr |> should equal 2
    s.LastAddr |> should equal 0x1000 // ラインはパターンの読みで終わる

let private mkBus () =
    let cart = mkCart ()
    let mapper = (Mapper.create cart).Value
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror, Mapper96.ChrRamSize)
    Bus.create cart mapper (PpuState.create ()) ppuBus

let private slot0 (b: BusState) = b.PpuBus.ChrBanksBuffer.[0] / 0x1000

[<Fact>]
let ``$2006 の 2 回目で $2xxx に入ると CHR スロットが替わる（1 回目では替わらない）`` () =
    let b = mkBus ()
    let b = Bus.write b 0x2006us 0x00uy
    let b = Bus.write b 0x2006us 0x00uy // V = $0000
    let b = Bus.write b 0x2006us 0x21uy // 1 回目: T だけ。バスには乗らない
    slot0 b |> should equal 0

    let b = Bus.write b 0x2006us 0x00uy // 2 回目: V = $2100 → 内側 1
    slot0 b |> should equal 1

[<Fact>]
let ``$2007 で CHR を書くと、$2006 で選んだ内側のバンクに入る`` () =
    let b = mkBus ()
    // $2300 に入って内側 3 を選び、$0000 へ戻って 1 バイト書く
    let b = Bus.write b 0x2006us 0x23uy
    let b = Bus.write b 0x2006us 0x00uy
    let b = Bus.write b 0x2006us 0x00uy
    let b = Bus.write b 0x2006us 0x10uy // V = $0010（$0xxx へ出る）
    let b = Bus.write b 0x2007us 0xABuy

    // CHR-RAM の 3 × 4KB + $10 に入っている
    b.PpuBus.SnapshotChr().[3 * 0x1000 + 0x10] |> should equal 0xABuy

[<Fact>]
let ``描画のラインでは、行の上位 2 ビットのバンクになる`` () =
    let b = mkBus ()
    b.Ppu.Mask <- PpuState.MaskBgEnable
    b.Ppu.Scanline <- 0
    b.Ppu.V <- 0x0100us // 行 8（bit8-9 = 1）
    b.Ppu.T <- 0x0100us

    PpuBackground.catchUpFetch b.Ppu b.PpuBus 4 |> ignore
    slot0 b |> should equal 1
