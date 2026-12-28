module FsNes.Core.Tests.Unit.Mapper.Mapper80Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

// PRG/CHR をバンク番号で埋めた Mapper 80(Taito X1-005) カートリッジ。
let private mkCart (prgSize: int) (chrSize: int) (mirror: NametableMirror) =
    { Header =
        { Mapper = 80
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = mirror
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000))
      ChrRom = Array.init chrSize (fun i -> byte (i / 0x400))
      PrgRam = Array.zeroCreate<byte> 8192 }

let private initial (mirror: NametableMirror) = TaitoX1005(Mapper80.initial mirror)

/// $7EF0 帯レジスタ書き込み（Mapper.applyTaitoX1005Write 経由）。
let private regWrite (st: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : MapperState =
    match Mapper.applyTaitoX1005Write st cart addr value with
    | ValueSome s -> s
    | ValueNone -> failwithf "expected Taito write at $%04X" (int addr)

[<Fact>]
let ``create は mapper 80 で TaitoX1005 を返す（mirror は header）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Vertical

    match Mapper.create cart with
    | Some(TaitoX1005 s) ->
        s.Mirror |> should equal Vertical
        s.RamPermission |> should equal 0uy
    | other -> failwithf "unexpected %A" other

[<Fact>]
let ``PRG: $7EFA/$7EFC/$7EFE が $8000/$A000/$C000 を選び $E000 は last 固定`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal // 16 banks → last=15
    let st0 = initial Horizontal

    let st =
        st0
        |> fun s -> regWrite s cart 0x7EFAus 3uy
        |> fun s -> regWrite s cart 0x7EFCus 5uy
        |> fun s -> regWrite s cart 0x7EFEus 7uy

    Mapper.cpuRead st cart 0x8000us |> should equal 3uy
    Mapper.cpuRead st cart 0xA000us |> should equal 5uy
    Mapper.cpuRead st cart 0xC000us |> should equal 7uy
    Mapper.cpuRead st cart 0xE000us |> should equal 15uy // last

[<Fact>]
let ``PRG レジスタの alias 番地($7EFB/$7EFD/$7EFF)も同じ窓を更新する`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let st = regWrite (initial Horizontal) cart 0x7EFBus 4uy
    Mapper.cpuRead st cart 0x8000us |> should equal 4uy

[<Fact>]
let ``CHR: $7EF0/$7EF1 は 2KB 連続(value/value+1)・$7EF2-5 は 1KB`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal

    let st =
        (initial Horizontal,
         [ 0x7EF0us, 2uy
           0x7EF1us, 8uy
           0x7EF2us, 10uy
           0x7EF3us, 11uy
           0x7EF4us, 12uy
           0x7EF5us, 13uy ])
        ||> List.fold (fun s (a, v) -> regWrite s cart a v)

    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (2 * 0x400)
    offs.[1] |> should equal (3 * 0x400) // value+1（LSB drop 無し）
    offs.[2] |> should equal (8 * 0x400)
    offs.[3] |> should equal (9 * 0x400)
    offs.[4] |> should equal (10 * 0x400)
    offs.[5] |> should equal (11 * 0x400)
    offs.[6] |> should equal (12 * 0x400)
    offs.[7] |> should equal (13 * 0x400)

[<Fact>]
let ``CHR: $7EF0 に奇数を書いても LSB drop せず value/value+1`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let st = regWrite (initial Horizontal) cart 0x7EF0us 5uy
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (5 * 0x400)
    offs.[1] |> should equal (6 * 0x400)

[<Fact>]
let ``mirror: $7EF6 bit0=1 で Vertical・0 で Horizontal`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let stV = regWrite (initial Horizontal) cart 0x7EF6us 1uy
    Mapper.currentMirror stV cart |> should equal Vertical
    let stH = regWrite stV cart 0x7EF7us 0uy // alias
    Mapper.currentMirror stH cart |> should equal Horizontal

[<Fact>]
let ``prgRamEnabled は false（汎用 8KB 窓を使わない）`` () =
    Mapper.prgRamEnabled (initial Horizontal) |> should equal false

[<Fact>]
let ``$7F00 RAM は permission=0xA3 のときだけ R/W（128B mirror）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let st0 = initial Horizontal

    let st1 =
        match Mapper.applyTaitoX1005Write st0 cart 0x7F10us 0xABuy with
        | ValueSome s -> s
        | ValueNone -> failwith "expected owning"

    match Mapper.taitoX1005Read st1 cart 0x7F10us with
    | ValueSome b -> b |> should equal 0xFFuy
    | ValueNone -> failwith "expected owning"

    let st2 = regWrite st1 cart 0x7EF8us Mapper80.RamUnlock

    match Mapper.applyTaitoX1005Write st2 cart 0x7F10us 0xCDuy with
    | ValueSome _ -> ()
    | ValueNone -> failwith "expected owning"

    match Mapper.taitoX1005Read st2 cart 0x7F10us with
    | ValueSome b -> b |> should equal 0xCDuy
    | ValueNone -> failwith "expected owning"

    // $7F10 と $7F90 は同じ場所（addr & 0x7F）
    match Mapper.taitoX1005Read st2 cart 0x7F90us with
    | ValueSome b -> b |> should equal 0xCDuy
    | ValueNone -> failwith "expected owning"

    cart.PrgRam.[0x10] |> should equal 0xCDuy // 先頭 128B に載る

let private mkBus (cart: Cartridge) : BusState =
    let mapper = Mapper.create cart |> Option.get
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper (PpuState.create ()) ppuBus

[<Fact>]
let ``Bus end-to-end: $7EFA で PRG 切替・$7EF6 で mirror・syncPpu まで通る`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let bus0 = mkBus cart

    let bus1 = Bus.write bus0 0x7EFAus 2uy
    Bus.peek bus1 0x8000us |> should equal 2uy

    let bus2 = Bus.write bus1 0x7EF6us 1uy
    Mapper.currentMirror bus2.Mapper cart |> should equal Vertical
    bus2.PpuBus.Mirror |> should equal Vertical

[<Fact>]
let ``Bus: unlock 後 $7F00 が R/W できる`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal
    let bus0 = mkBus cart
    let bus1 = Bus.write bus0 0x7EF9us Mapper80.RamUnlock // alias $7EF9
    let bus2 = Bus.write bus1 0x7F00us 0x42uy
    let _, b = Bus.read bus2 0x7F00us
    b |> should equal 0x42uy
    let _, b2 = Bus.read bus2 0x7F80us
    b2 |> should equal 0x42uy

[<Fact>]
let ``Taito 以外の taitoX1005Read/Write は ValueNone`` () =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 1
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.zeroCreate 32768
          ChrRom = Array.zeroCreate 8192
          PrgRam = Array.zeroCreate 8192 }

    // ValueOption は FsUnit の equal で判定が揺れるので match で見る
    match Mapper.taitoX1005Read Nrom cart 0x7F00us with
    | ValueNone -> ()
    | ValueSome _ -> failwith "expected ValueNone for non-Taito read"

    match Mapper.applyTaitoX1005Write Nrom cart 0x7EF0us 1uy with
    | ValueNone -> ()
    | ValueSome _ -> failwith "expected ValueNone for non-Taito write"

[<Fact>]
let ``prgBankOffsets は cpuRead と一致する`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) Horizontal

    let st =
        (initial Horizontal, [ 0x7EFAus, 1uy; 0x7EFCus, 2uy; 0x7EFEus, 3uy ])
        ||> List.fold (fun s (a, v) -> regWrite s cart a v)

    let offs = Mapper.prgBankOffsets st cart
    byte (offs.[0] / 0x2000) |> should equal (Mapper.cpuRead st cart 0x8000us)
    byte (offs.[1] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xA000us)
    byte (offs.[2] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xC000us)
    byte (offs.[3] / 0x2000) |> should equal (Mapper.cpuRead st cart 0xE000us)
