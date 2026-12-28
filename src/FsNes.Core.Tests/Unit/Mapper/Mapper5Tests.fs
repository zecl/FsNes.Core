module FsNes.Core.Tests.Unit.Mapper.Mapper5Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// PRG は 8KB・CHR は 1KB バンクごとに、自分のバンク番号で全バイトを埋める
let private mkCart (prgSize: int) (chrSize: int) =
    { Header =
        { Mapper = 5
          PrgBanks = prgSize / (16 * 1024)
          ChrBanks = chrSize / (8 * 1024)
          Mirror = Horizontal
          HasBattery = true
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init prgSize (fun i -> byte (i / 0x2000)) // 各 8KB バンクを番号で埋める
      ChrRom = Array.init chrSize (fun i -> byte (i / 0x400)) // 各 1KB バンクを番号で埋める
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``CHR mode 3(1K): 各 $5120-$5127 が 1KB スロットを直接選ぶ`` () =
    let cart = mkCart (128 * 1024) (256 * 1024)

    let st =
        { Mapper5.initial with
            ChrMode = 3
            ChrBanks = [| 1; 2; 3; 4; 5; 6; 7; 8 |] }

    Mapper5.chrBankOffsets st cart
    |> should equal [| 0x400; 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00; 0x2000 |]

[<Fact>]
let ``CHR mode 2(2K): reg1/3/5/7 が 2KB=1KB×2 スロットに展開`` () =
    let cart = mkCart (128 * 1024) (256 * 1024)

    let st =
        { Mapper5.initial with
            ChrMode = 2
            ChrBanks = [| 9; 1; 9; 2; 9; 3; 9; 4 |] } // reg0/2/4/6 は無視

    Mapper5.chrBankOffsets st cart
    |> should equal [| 0x800; 0xC00; 0x1000; 0x1400; 0x1800; 0x1C00; 0x2000; 0x2400 |]

[<Fact>]
let ``CHR mode 1(4K): reg3 が $0000 側・reg7 が $1000 側の 4KB`` () =
    let cart = mkCart (128 * 1024) (256 * 1024)

    let st =
        { Mapper5.initial with
            ChrMode = 1
            ChrBanks = [| 9; 9; 9; 1; 9; 9; 9; 2 |] } // reg3=1 / reg7=2

    Mapper5.chrBankOffsets st cart
    |> should equal [| 0x1000; 0x1400; 0x1800; 0x1C00; 0x2000; 0x2400; 0x2800; 0x2C00 |]

[<Fact>]
let ``CHR mode 0(8K): reg7 が 8KB 全域を選ぶ`` () =
    let cart = mkCart (128 * 1024) (256 * 1024)

    let st =
        { Mapper5.initial with
            ChrMode = 0
            ChrBanks = [| 9; 9; 9; 9; 9; 9; 9; 1 |] } // reg7=1 → 8KB bank1

    Mapper5.chrBankOffsets st cart
    |> should equal [| 0x2000; 0x2400; 0x2800; 0x2C00; 0x3000; 0x3400; 0x3800; 0x3C00 |]

[<Fact>]
let ``CHR: バンク過大は chr 長でクランプ`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // CHR 32KB = 32 の 1KB バンク

    let st =
        { Mapper5.initial with
            ChrMode = 3
            ChrBanks = [| 32; 0; 0; 0; 0; 0; 0; 0 |] } // 32 % 32 = 0

    (Mapper5.chrBankOffsets st cart).[0] |> should equal 0

[<Fact>]
let ``PRG mode 3(8K×4): $5114-$5117 が各 8KB 窓を選ぶ(ROM)`` () =
    let cart = mkCart (128 * 1024) (32 * 1024) // PRG 128KB = 16 の 8KB バンク

    let st =
        { Mapper5.initial with
            PrgMode = 3
            PrgBanks = [| 0x83uy; 0x84uy; 0x85uy; 0x86uy |] } // bit7=1(ROM) + bank3/4/5/6

    Mapper5.cpuRead st cart 0x8000us |> should equal 3uy
    Mapper5.cpuRead st cart 0xA000us |> should equal 4uy
    Mapper5.cpuRead st cart 0xC000us |> should equal 5uy
    Mapper5.cpuRead st cart 0xE000us |> should equal 6uy

[<Fact>]
let ``PRG mode 3: bit7=0 の窓は PRG-RAM を読む`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)
    cart.PrgRam.[0] <- 0xABuy // PRG-RAM bank0 offset0

    let st =
        { Mapper5.initial with
            PrgMode = 3
            PrgBanks = [| 0x00uy; 0x84uy; 0x85uy; 0x86uy |] } // $5114 bit7=0 → RAM bank0

    Mapper5.cpuRead st cart 0x8000us |> should equal 0xABuy // PRG-RAM
    Mapper5.cpuRead st cart 0xA000us |> should equal 4uy // 他窓は ROM のまま

[<Fact>]
let ``PRG mode 0(32K): $5117 が 32KB 整列で全窓を連続選択`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    let st =
        { Mapper5.initial with
            PrgMode = 0
            PrgBanks = [| 0uy; 0uy; 0uy; 0x8Auy |] } // $5117 bank10 → &~3=8

    Mapper5.cpuRead st cart 0x8000us |> should equal 8uy
    Mapper5.cpuRead st cart 0xA000us |> should equal 9uy
    Mapper5.cpuRead st cart 0xC000us |> should equal 10uy
    Mapper5.cpuRead st cart 0xE000us |> should equal 11uy

[<Fact>]
let ``PRG mode 1(16K): $5115 が $8000-$BFFF・$5117 が $C000-$FFFF`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    let st =
        { Mapper5.initial with
            PrgMode = 1
            PrgBanks = [| 0uy; 0x84uy; 0uy; 0x88uy |] } // $5115 bank4(&~1=4) / $5117 bank8(&~1=8)

    Mapper5.cpuRead st cart 0x8000us |> should equal 4uy
    Mapper5.cpuRead st cart 0xA000us |> should equal 5uy
    Mapper5.cpuRead st cart 0xC000us |> should equal 8uy
    Mapper5.cpuRead st cart 0xE000us |> should equal 9uy

[<Fact>]
let ``PRG mode 2(16K+8K+8K): $5115=16K・$5116=8K・$5117=8K`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    let st =
        { Mapper5.initial with
            PrgMode = 2
            PrgBanks = [| 0uy; 0x84uy; 0x8Auy; 0x8Cuy |] } // 16K bank4 / 8K bank10 / 8K bank12

    Mapper5.cpuRead st cart 0x8000us |> should equal 4uy
    Mapper5.cpuRead st cart 0xA000us |> should equal 5uy
    Mapper5.cpuRead st cart 0xC000us |> should equal 10uy
    Mapper5.cpuRead st cart 0xE000us |> should equal 12uy

[<Fact>]
let ``PRG: $5117 は bit7=0 でも常に ROM`` () =
    let cart = mkCart (128 * 1024) (32 * 1024)

    let st =
        { Mapper5.initial with
            PrgMode = 3
            PrgBanks = [| 0x80uy; 0x80uy; 0x80uy; 0x06uy |] } // $5117=0x06(bit7=0) でも ROM bank6

    Mapper5.cpuRead st cart 0xE000us |> should equal 6uy

[<Fact>]
let ``write $5100/$5101: PRG/CHR mode を下位2bit で格納`` () =
    let st =
        Mapper5.write (Mapper5.write Mapper5.initial 0x5100us 0x02uy) 0x5101us 0x01uy

    st.PrgMode |> should equal 2
    st.ChrMode |> should equal 1

[<Fact>]
let ``write $5114-$5117: PRG バンク raw を配列コピーで格納`` () =
    let st =
        (Mapper5.initial, [ 0x5114us, 0x81uy; 0x5115us, 0x82uy; 0x5116us, 0x83uy; 0x5117us, 0x84uy ])
        ||> List.fold (fun s (a, v) -> Mapper5.write s a v)

    st.PrgBanks |> should equal [| 0x81uy; 0x82uy; 0x83uy; 0x84uy |]

[<Fact>]
let ``write $5120-$5127: CHR バンクを配列コピーで格納`` () =
    let st =
        (Mapper5.initial, [ 0..7 ])
        ||> List.fold (fun s i -> Mapper5.write s (uint16 (0x5120 + i)) (byte (i + 1)))

    st.ChrBanks |> should equal [| 1; 2; 3; 4; 5; 6; 7; 8 |]

[<Fact>]
let ``write $5105/$5106/$5107/$5113/$5130: 各レジスタを格納`` () =
    let st =
        (Mapper5.initial,
         [ 0x5105us, 0xE4uy // NT mapping
           0x5106us, 0x2Auy // fill tile
           0x5107us, 0x03uy // fill attr（2bit）
           0x5113us, 0x05uy // PRG-RAM bank
           0x5130us, 0x02uy ]) // CHR upper
        ||> List.fold (fun s (a, v) -> Mapper5.write s a v)

    st.NtMapping |> should equal 0xE4uy
    st.FillTile |> should equal 0x2Auy
    st.FillAttr |> should equal 0x03uy
    st.PrgRamBank |> should equal 5
    st.ChrUpper |> should equal 2

[<Fact>]
let ``write $5104: ExRAM mode を下位2bit で格納`` () =
    let st = Mapper5.write Mapper5.initial 0x5104us 0x02uy // mode2=RAM writable
    st.ExRamMode |> should equal 2

[<Fact>]
let ``write: banking 外アドレスは State 不変`` () =
    let st =
        Mapper5.write (Mapper5.write Mapper5.initial 0x5205us 0xFFuy) 0x5C00us 0xFFuy

    st |> should equal Mapper5.initial

[<Fact>]
let ``ntSources: $5105 の 2bit×4 を sentinel(-1..-4) に符号化`` () =
    // $5105 = 0b11_10_01_00。slot0=CIRAM0(-1) / slot1=CIRAM1(-2) / slot2=ExRAM(-3) / slot3=fill(-4)
    let st =
        { Mapper5.initial with
            NtMapping = 0xE4uy }

    Mapper5.ntSources st |> should equal [| -1; -2; -3; -4 |]

[<Fact>]
let ``ntSources: 全 slot CIRAM0 は全て -1`` () =
    let st =
        { Mapper5.initial with
            NtMapping = 0x00uy }

    Mapper5.ntSources st |> should equal [| -1; -1; -1; -1 |]

[<Fact>]
let ``prgRamWritable: $5102=2 かつ $5103=1 でのみ true`` () =
    let mk r1 r2 =
        Mapper5.write (Mapper5.write Mapper5.initial 0x5102us r1) 0x5103us r2

    Mapper5.prgRamWritable (mk 0x02uy 0x01uy) |> should equal true
    Mapper5.prgRamWritable (mk 0x02uy 0x00uy) |> should equal false
    Mapper5.prgRamWritable (mk 0x01uy 0x01uy) |> should equal false
    Mapper5.prgRamWritable (mk 0x00uy 0x00uy) |> should equal false

[<Fact>]
let ``mmc5StatusRead: 可視 scanline(0-239) && 描画中 は bit6=1`` () =
    Mapper5.mmc5StatusRead 0 true |> should equal 0x40uy // 先頭可視
    Mapper5.mmc5StatusRead 100 true |> should equal 0x40uy
    Mapper5.mmc5StatusRead 239 true |> should equal 0x40uy // 末尾可視

[<Fact>]
let ``mmc5StatusRead: 描画 off は bit6=0`` () =
    Mapper5.mmc5StatusRead 100 false |> should equal 0x00uy

[<Fact>]
let ``mmc5StatusRead: vblank/post-render(240+) は bit6=0`` () =
    Mapper5.mmc5StatusRead 240 true |> should equal 0x00uy // post-render
    Mapper5.mmc5StatusRead 250 true |> should equal 0x00uy // vblank
    Mapper5.mmc5StatusRead 261 true |> should equal 0x00uy // pre-render

[<Fact>]
let ``mmc5StatusRead: bit7(IRQ pending)は常に 0`` () =
    Mapper5.mmc5StatusRead 100 true &&& 0x80uy |> should equal 0x00uy

[<Fact>]
let ``isRendering: 可視 scanline(0-239) && 描画中で true`` () =
    Mapper5.isRendering 0 true |> should equal true
    Mapper5.isRendering 239 true |> should equal true
    Mapper5.isRendering 100 true |> should equal true

[<Fact>]
let ``isRendering: 描画 off / vblank(240+) で false`` () =
    Mapper5.isRendering 100 false |> should equal false // off
    Mapper5.isRendering 240 true |> should equal false // post-render
    Mapper5.isRendering 261 true |> should equal false // pre-render

[<Fact>]
let ``cpuCanWriteExRam: モード %10 は描画中でも V-blank でも書ける`` () =
    Mapper5.cpuCanWriteExRam 2 true |> should equal true
    Mapper5.cpuCanWriteExRam 2 false |> should equal true

[<Fact>]
let ``cpuCanWriteExRam: モード %00 %01 は描画中だけ書け、描画していないときの書き込みは捨てる`` () =
    Mapper5.cpuCanWriteExRam 0 true |> should equal true
    Mapper5.cpuCanWriteExRam 1 true |> should equal true
    Mapper5.cpuCanWriteExRam 0 false |> should equal false
    Mapper5.cpuCanWriteExRam 1 false |> should equal false

[<Fact>]
let ``cpuCanWriteExRam: モード %11 は読むだけで書けない`` () =
    Mapper5.cpuCanWriteExRam 3 true |> should equal false
    Mapper5.cpuCanWriteExRam 3 false |> should equal false

[<Theory>]
[<InlineData(0, "20 21 22 23 24 25 26 27")>]
[<InlineData(1, "10 11 12 13 10 11 12 13")>]
[<InlineData(2, "4 5 8 9 4 5 8 9")>]
[<InlineData(3, "1 2 3 4 1 2 3 4")>]
let ``$5128-$512B: CHR モードごとの 1 KB の並び`` (mode: int) (want: string) =
    let cart = mkCart (128 * 1024) (256 * 1024)

    let st =
        (Mapper5.write Mapper5.initial 0x5101us (byte mode), [ 0..3 ])
        ||> List.fold (fun s i -> Mapper5.write s (uint16 (0x5128 + i)) (byte (i + 1)))

    let offsets = Array.zeroCreate 8
    Mapper5.chrBgBankOffsetsInto offsets st cart

    offsets
    |> Array.map (fun o -> sprintf "%X" (o / 0x400))
    |> String.concat " "
    |> should equal want

[<Fact>]
let ``$5128-$512B: $5130 の上位 2 bit が付く`` () =
    let cart = mkCart (128 * 1024) (1024 * 1024)

    let st =
        (Mapper5.initial, [ 0x5101us, 3uy; 0x5130us, 2uy; 0x5128us, 5uy ])
        ||> List.fold (fun s (a, v) -> Mapper5.write s a v)

    let offsets = Array.zeroCreate 8
    Mapper5.chrBgBankOffsetsInto offsets st cart
    offsets.[0] |> should equal (0x205 * 0x400)
