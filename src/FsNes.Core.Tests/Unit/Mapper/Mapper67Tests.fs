module FsNes.Core.Tests.Unit.Mapper.Mapper67Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// mapper 67（Sunsoft-3）。番地は 0xF800 のマスクで見る（mapper 68 は 0xF000）。
// PRG は 16KB・CHR は 1KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 67
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Vertical // header の値。実際のミラーは $E800 で決まる
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x4000)) // 各 16KB バンク=番号
      ChrRom = Array.init chrSize (fun i -> byte ((i / 0x400) &&& 0xFF)) // 各 1KB バンク=番号
      PrgRam = Array.zeroCreate<byte> 8192 }

/// 書き込みを順に State へ当てる
let private writes (pairs: (uint16 * byte) list) =
    (Mapper67.initial, pairs)
    ||> List.fold (fun s (addr, v) -> Mapper67.write s addr v)

[<Fact>]
let ``PRG: $F800 bank が $8000-$BFFF 窓・$C000-$FFFF は固定最終`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 8 の 16KB バンク（last=7）
    let st = writes [ 0xF800us, 3uy ]
    Mapper67.cpuRead st cart 0x8000us |> should equal 3uy
    Mapper67.cpuRead st cart 0xBFFFus |> should equal 3uy
    Mapper67.cpuRead st cart 0xC000us |> should equal 7uy
    Mapper67.cpuRead st cart 0xFFFFus |> should equal 7uy

[<Fact>]
let ``PRG: power-on 直後に $C000 が最終バンクを指す`` () =
    // バンクを書く前に $C000 の起動コードへ飛ぶ ROM があるので、初期値で最終バンクを指す
    let cart = mkCart (128 * 1024) (128 * 1024)
    Mapper67.cpuRead Mapper67.initial cart 0xC000us |> should equal 7uy
    Mapper67.cpuRead Mapper67.initial cart 0xFFFFus |> should equal 7uy
    Mapper67.cpuRead Mapper67.initial cart 0x8000us |> should equal 0uy // 可変窓は bank0

[<Fact>]
let ``PRG: bank は %numBank16 でクランプ`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 8 バンク
    let st = writes [ 0xF800us, 0x0Auy ] // 10 % 8 = 2
    Mapper67.cpuRead st cart 0x8000us |> should equal 2uy

[<Fact>]
let ``decode: $8000 書込は no-op・$8800 が CHR bank0`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    writes [ 0x8000us, 0x3Fuy ] |> should equal Mapper67.initial
    let st = writes [ 0x8800us, 5uy ]
    (Mapper67.chrBankOffsets st cart).[0] |> should equal (5 * 0x800)

[<Fact>]
let ``decode: $F000 書込は no-op（PRG は $F800 のみ）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = writes [ 0xF000us, 3uy ]
    Mapper67.cpuRead st cart 0x8000us |> should equal 0uy // bank 変わらず

[<Fact>]
let ``decode: IRQ 帯 $C800/$D800 は banking State を変えない`` () =
    writes [ 0xC800us, 0xFFuy; 0xD800us, 0x10uy ] |> should equal Mapper67.initial

[<Fact>]
let ``CHR: 4 レジスタが 2KB×4（各 1KB×2 に展開）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    let st = writes [ 0x8800us, 2uy; 0x9800us, 4uy; 0xA800us, 6uy; 0xB800us, 8uy ]

    let offs = Mapper67.chrBankOffsets st cart
    offs.[0] |> should equal (2 * 0x800) // reg0=2KB bank2 → slot0(前半1KB)
    offs.[1] |> should equal (2 * 0x800 + 0x400) // slot1(後半1KB)
    offs.[2] |> should equal (4 * 0x800)
    offs.[3] |> should equal (4 * 0x800 + 0x400)
    offs.[4] |> should equal (6 * 0x800)
    offs.[6] |> should equal (8 * 0x800)
    offs.[7] |> should equal (8 * 0x800 + 0x400)

[<Fact>]
let ``CHR: bank は %numChr2k でクランプ`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // CHR 32KB = 16 の 2KB バンク
    let st = writes [ 0x8800us, 20uy ] // 20 % 16 = 4
    (Mapper67.chrBankOffsets st cart).[0] |> should equal (4 * 0x800)

[<Fact>]
let ``mirror: $E800 bits1-0 が 4 モードへ写像`` () =
    Mapper67.mirrorMode (writes [ 0xE800us, 0uy ]) |> should equal Vertical
    Mapper67.mirrorMode (writes [ 0xE800us, 1uy ]) |> should equal Horizontal

    Mapper67.mirrorMode (writes [ 0xE800us, 2uy ]) |> should equal SingleScreenLower

    Mapper67.mirrorMode (writes [ 0xE800us, 3uy ]) |> should equal SingleScreenUpper

[<Fact>]
let ``mirror: bits1-0 以外は無視される`` () =
    Mapper67.mirrorMode (writes [ 0xE800us, 0xFDuy ]) // 0xFD &&& 3 = 1
    |> should equal Horizontal

[<Fact>]
let ``mirror: power-on 既定は Vertical`` () =
    Mapper67.mirrorMode Mapper67.initial |> should equal Vertical

[<Fact>]
let ``MapperState: mapper67 で Sunsoft3 case を生成する`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)

    match Mapper.create cart with
    | Some(Sunsoft3(s, _)) -> s |> should equal Mapper67.initial
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``MapperState: cpuWrite/cpuRead が PRG banking を通す`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0xF800us 3uy
    Mapper.cpuRead st2 cart 0x8000us |> should equal 3uy
    Mapper.cpuRead st2 cart 0xC000us |> should equal 7uy // 固定最終

[<Fact>]
let ``MapperState: currentMirror が $E800 の動的ミラーを反映する`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = (Mapper.create cart).Value
    Mapper.currentMirror st cart |> should equal Vertical // power-on 既定

    Mapper.currentMirror (Mapper.cpuWrite st cart 0xE800us 1uy) cart
    |> should equal Horizontal

    Mapper.currentMirror (Mapper.cpuWrite st cart 0xE800us 2uy) cart
    |> should equal SingleScreenLower

[<Fact>]
let ``MapperState: applySunsoft3IrqWrite が $C800/$D800/$8000 を IRQ カウンタへ振り分ける`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = (Mapper.create cart).Value
    // counter=1（$C800 に 1 回目=上位 0x00 / 2 回目=下位 0x01）→ $D800 bit4 で enable
    Mapper.applySunsoft3IrqWrite st 0xC800us 0x00uy
    Mapper.applySunsoft3IrqWrite st 0xC800us 0x01uy
    Mapper.applySunsoft3IrqWrite st 0xD800us 0x10uy
    Mapper.cycleIrqPending st |> should equal false
    Mapper.tickCycleIrq st // 1 → 0
    Mapper.cycleIrqPending st |> should equal false
    Mapper.tickCycleIrq st // 0 → 0xFFFF underflow で発火
    Mapper.cycleIrqPending st |> should equal true
    Mapper.applySunsoft3IrqWrite st 0xD800us 0x00uy
    Mapper.cycleIrqPending st |> should equal true
    Mapper.applySunsoft3IrqWrite st 0x8000us 0x00uy
    Mapper.cycleIrqPending st |> should equal false

[<Fact>]
let ``MapperState: IRQ 帯書込は banking State を汚さない`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0xC800us 0xFFuy

    match st2 with
    | Sunsoft3(s, _) -> s |> should equal Mapper67.initial
    | other -> failwithf "expected Sunsoft3, got %A" other

[<Fact>]
let ``MapperState: chrBankOffsets / prgBankOffsets を通す`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    let st = (Mapper.create cart).Value
    let st2 = Mapper.cpuWrite st cart 0x9800us 4uy
    (Mapper.chrBankOffsets st2 cart).[2] |> should equal (4 * 0x800)
    (Mapper.prgBankOffsets st2 cart).[2] |> should equal (7 * 0x4000) // 固定最終

[<Fact>]
let ``MapperState: PRG-RAM は無効（Sunsoft-3 に work RAM 無し）`` () =
    let cart = mkCart (128 * 1024) (128 * 1024)
    Mapper.prgRamEnabled (Mapper.create cart).Value |> should equal false

[<Fact>]
let ``prgBankOffsets: 16KB 可変+固定最終を 8KB×4 窓へ展開`` () =
    let cart = mkCart (128 * 1024) (128 * 1024) // 8 の 16KB バンク（last=7 → byte offset 7*0x4000）
    let st = writes [ 0xF800us, 3uy ]
    let offs = Mapper67.prgBankOffsets st cart
    offs.[0] |> should equal (3 * 0x4000) // $8000（可変16KB 前半）
    offs.[1] |> should equal (3 * 0x4000 + 0x2000) // $A000（同 後半）
    offs.[2] |> should equal (7 * 0x4000) // $C000（固定最終 前半）
    offs.[3] |> should equal (7 * 0x4000 + 0x2000) // $E000（同 後半）
