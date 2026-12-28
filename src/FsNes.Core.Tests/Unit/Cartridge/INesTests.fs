module FsNes.Core.Tests.Unit.Cartridge.INesTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support.NestestRunner

// 16KB PRG + 8KB CHR の最小 iNES。flags6 / flags7 を差し替えてヘッダ挙動を検証する
let private minimalInes (flags6: byte) (flags7: byte) =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           0x01uy // 16KB PRG
           0x01uy // 8KB CHR
           flags6
           flags7
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    Array.append header (Array.zeroCreate<byte> (16 * 1024 + 8 * 1024))

[<Fact>]
let ``INes は vertical mirroring フラグを Mapper 0 として扱う`` () =
    match INes.parse (minimalInes 0x01uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 0
        cart.Header.Mirror |> should equal Vertical

[<Fact>]
let ``INes は Mapper 1 を受け入れる`` () =
    // flags6 の上位 4bit が 1 で Mapper 1（MMC1）
    match INes.parse (minimalInes 0x10uy 0x00uy) with
    | Error e -> failwith $"expected Mapper 1 to parse: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 1

[<Fact>]
let ``INes は Mapper 4 を受け入れる`` () =
    // flags6 の上位 4bit が 4 で Mapper 4（MMC3）
    match INes.parse (minimalInes 0x40uy 0x00uy) with
    | Error e -> failwith $"expected Mapper 4 to parse: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 4

[<Fact>]
let ``INes は任意の mapper 番号を parse する（サポートしているかは見ない）`` () =
    for (flags6, expected) in [ (0x20uy, 2); (0x70uy, 7); (0x50uy, 5) ] do
        match INes.parse (minimalInes flags6 0x00uy) with
        | Error e -> failwith $"expected parse Ok for mapper {expected}: {e}"
        | Ok cart -> cart.Header.Mapper |> should equal expected

[<Fact>]
let ``loadRom がサポート判定の単一ソース（Mapper.create None なら UnsupportedMapper）`` () =
    let tmp = System.IO.Path.GetTempFileName()

    try
        System.IO.File.WriteAllBytes(tmp, minimalInes 0x00uy 0x00uy) // mapper 0

        match NesMachine.loadRom tmp with
        | Ok _ -> ()
        | Error e -> failwith $"expected mapper 0 to load: {e}"

        System.IO.File.WriteAllBytes(tmp, minimalInes 0x30uy 0x60uy) // mapper 99（未対応・0x63）

        match NesMachine.loadRom tmp with
        | Error(INes.UnsupportedMapper 99) -> () // parse は通るが load で弾く
        | Ok _ -> failwith "expected UnsupportedMapper 99"
        | Error e -> failwith $"unexpected error: {e}"
    finally
        System.IO.File.Delete tmp

/// NES 2.0 ヘッダ（byte7 bits3-2 = 10b）。byte8（mapper 上位 + submapper）と
/// byte9（PRG/CHR サイズ上位）を任意に差し替えられる。PRG/CHR の本体は 16KB/8KB 固定。
let private nes2Ines (flags6: byte) (flags7hi: byte) (byte8: byte) (byte9: byte) =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           0x01uy // PRG 下位 = 1
           0x01uy // CHR 下位 = 1
           flags6
           (flags7hi &&& 0xF0uy) ||| 0x08uy // bits3-2 = 10b
           byte8
           byte9
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    Array.append header (Array.zeroCreate<byte> (16 * 1024 + 8 * 1024))

[<Fact>]
let ``INes は NES 2.0 ヘッダを受け入れる`` () =
    match INes.parse (nes2Ines 0x00uy 0x00uy 0x00uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 0
        cart.PrgRom.Length |> should equal (16 * 1024)
        cart.ChrRom.Length |> should equal (8 * 1024)

[<Fact>]
let ``INes は NES 2.0 の mapper 上位ビット（byte8）を読む`` () =
    // mapper = byte6 上位 4bit | byte7 上位 4bit | byte8 下位 4bit << 8
    // 1 | (2 <<< 4) | (3 <<< 8) = 0x321 = 801
    match INes.parse (nes2Ines 0x10uy 0x20uy 0x03uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 0x321

[<Fact>]
let ``INes は NES 2.0 の byte8 上位 4bit（submapper）を mapper 番号に混ぜない`` () =
    match INes.parse (nes2Ines 0x30uy 0x00uy 0xF0uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 3

[<Fact>]
let ``INes は NES 2.0 の PRG サイズ上位ビット（byte9 下位）を読む`` () =
    // 上位ビットを無視すると 16KB + 8KB で足りて Ok になるので、FileTooSmall になることで見る
    match INes.parse (nes2Ines 0x00uy 0x00uy 0x00uy 0x01uy) with
    | Error(INes.FileTooSmall _) -> () // PRG = 1 | (1 <<< 8) = 257 バンクを要求
    | Error e -> failwith $"expected FileTooSmall, got {e}"
    | Ok _ -> failwith "PRG サイズ上位ビットが無視されている"

[<Fact>]
let ``INes は NES 2.0 の CHR サイズ上位ビット（byte9 上位）を読む`` () =
    match INes.parse (nes2Ines 0x00uy 0x00uy 0x00uy 0x10uy) with
    | Error(INes.FileTooSmall _) -> () // CHR = 1 | (1 <<< 8) = 257 バンクを要求
    | Error e -> failwith $"expected FileTooSmall, got {e}"
    | Ok _ -> failwith "CHR サイズ上位ビットが無視されている"

[<Fact>]
let ``INes は NES 2.0 の submapper（byte8 上位 4bit）を読む`` () =
    // 実例: 魁!!男塾は mapper 16 の submapper 4。sub5 とみなすとレジスタが $8000 側になり、バンクが切り替わらず停止する
    match INes.parse (nes2Ines 0x00uy 0x10uy 0x40uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 16
        cart.Header.Submapper |> should equal (Some 4)

[<Fact>]
let ``INes は submapper を byte8 の下位 4bit から読まない`` () =
    // 下位 4bit は mapper 番号の bit 11-8
    match INes.parse (nes2Ines 0x00uy 0x00uy 0x0Auy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Submapper |> should equal (Some 0)
        cart.Header.Mapper |> should equal 0xA00

[<Fact>]
let ``INes は iNES 1.0 では submapper を None にする`` () =
    // submapper は NES 2.0 にしか無い
    match INes.parse (minimalInes 0x10uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Submapper |> should equal None

[<Fact>]
let ``INes は NES 2.0 の指数形式サイズを未対応として拒否する`` () =
    // byte9 のニブルが 0xF のとき、byte4/5 はバンク数でなく指数の形になる
    for b9 in [ 0x0Fuy; 0xF0uy ] do
        match INes.parse (nes2Ines 0x00uy 0x00uy 0x00uy b9) with
        | Error INes.UnsupportedFormat -> ()
        | Error e -> failwith $"expected UnsupportedFormat, got {e}"
        | Ok _ -> failwith "指数形式が通ってしまった"

[<Fact>]
let ``INes は NES 2.0 でも archaic 判定に落ちない`` () =
    // NES 2.0 は byte12-15 が 0 でなくてもよい（タイミングの情報などが入る）
    let data = nes2Ines 0x30uy 0x40uy 0x00uy 0x00uy
    data.[15] <- 0x01uy

    match INes.parse data with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 67

/// byte 7 と byte 8-15 を差し替えられる最小の iNES。
/// 古い吸い出しツールは byte 7-15 に署名（"DiskDude!" など）を書き、byte 7 が mapper 番号の上位 4bit として誤読される
let private inesWithTail (flags6: byte) (flags7: byte) (tail: byte[]) =
    let header =
        Array.concat [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 0x01uy; 0x01uy; flags6; flags7 |]; tail ]

    Array.append header (Array.zeroCreate<byte> (16 * 1024 + 8 * 1024))

/// "DiskDude!" 署名で汚染されたヘッダ（byte 7 が 'D' = 0x44、byte 8-15 が "iskDude!"）。
let private diskDudeIines (flags6: byte) = inesWithTail flags6 0x44uy "iskDude!"B

[<Fact>]
let ``INes は DiskDude! 汚染ヘッダで byte7 を無視する`` () =
    // 実例: Elevator Action (Japan)。実体は NROM で、byte7 の 'D'（0x44）を読むと mapper 64 になる
    match INes.parse (diskDudeIines 0x01uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 0

[<Fact>]
let ``INes は DiskDude! 汚染でも byte6 側の mapper 下位 4bit は保つ`` () =
    // 実例: トランスフォーマー コンボイの謎。実体は CNROM（3）で、byte7 を混ぜると 67 になる
    match INes.parse (diskDudeIines 0x30uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 3

[<Fact>]
let ``INes は byte 12-15 が全ゼロなら byte7 の mapper 上位 4bit を使う`` () =
    match INes.parse (inesWithTail 0x30uy 0x40uy (Array.zeroCreate 8)) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 67

[<Fact>]
let ``INes は byte15 だけが非ゼロでも archaic と判定する`` () =
    // NESdev の判定の手順では、byte 12-15 が全部 0 のときだけ iNES 1.0 とみなす
    let tail = [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0x01uy |] // byte8-14=0, byte15=1

    match INes.parse (inesWithTail 0x30uy 0x40uy tail) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 3

[<Fact>]
let ``INes は archaic ヘッダでも submapper を None にする`` () =
    // archaic の byte8 は署名の一部（"iskDude!" の 'i'）
    match INes.parse (diskDudeIines 0x10uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Submapper |> should equal None

[<Fact>]
let ``INes は archaic 判定でも mirror/battery/trainer は byte6 から読む`` () =
    match INes.parse (diskDudeIines 0x03uy) with // bit0=垂直, bit1=battery
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mirror |> should equal Vertical
        cart.Header.HasBattery |> should equal true

[<Fact>]
let ``INes は battery フラグを読む`` () =
    // flags6 bit1 = 1 → バッテリーバックアップあり
    match INes.parse (minimalInes 0x02uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.HasBattery |> should equal true

[<Fact>]
let ``INes は 512-byte trainer をスキップする`` () =
    // flags6 bit2 = 1 → トレーナーあり。ヘッダ直後 512B をスキップして PRG を読む
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           0x01uy
           0x01uy
           0x04uy // bit2 = トレーナーあり
           0x00uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    let trainer = Array.create 512 0xAAuy
    let prg = Array.create (16 * 1024) 0x11uy
    let chr = Array.create (8 * 1024) 0x22uy
    let data = Array.concat [ header; trainer; prg; chr ]

    match INes.parse data with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.HasTrainer |> should equal true
        cart.PrgRom.Length |> should equal (16 * 1024)
        cart.PrgRom.[0] |> should equal 0x11uy
        cart.ChrRom.[0] |> should equal 0x22uy

[<Fact>]
let ``INes は 8KB PRG-RAM を確保する`` () =
    match INes.parse (minimalInes 0x00uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.PrgRam.Length |> should equal (8 * 1024)

[<Fact>]
let ``INes の PRG-RAM は既定でゼロ埋め（mapper 153 を除く）`` () =
    match INes.parse (minimalInes 0x00uy 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.PrgRam |> Array.forall (fun b -> b = 0uy) |> should equal true

let private nes2 (mapper: int) (flags6Low: byte) (wram: byte) =
    let rom =
        minimalInes (byte ((mapper &&& 0x0F) <<< 4) ||| flags6Low) (byte (mapper &&& 0xF0) ||| 0x08uy)

    rom.[10] <- wram
    rom

let private prgRamLength (data: byte[]) =
    match INes.parse data with
    | Ok cart -> cart.PrgRam.Length
    | Error e -> failwith $"parse failed: {e}"

[<Fact>]
let ``NES 2.0 のヘッダが WRAM を 0 と書いていれば、WRAM を付けない`` () =
    for mapper in [ 0; 1; 4; 10; 118; 155 ] do
        Assert.Equal((mapper, 0), (mapper, prgRamLength (nes2 mapper 0uy 0uy)))

[<Fact>]
let ``WRAM があるか、あるかどうか分からないヘッダなら、8KB を付ける`` () =
    prgRamLength (nes2 1 0uy 0x07uy) |> should equal 8192
    prgRamLength (nes2 1 0x02uy 0x70uy) |> should equal 8192
    prgRamLength (nes2 1 0x02uy 0uy) |> should equal 8192
    prgRamLength (minimalInes 0x10uy 0uy) |> should equal 8192
    prgRamLength (nes2 69 0uy 0uy) |> should equal 8192

[<Fact>]
let ``mapper 1 と 155 の WRAM は、byte 10 の合計が 32KB のときだけ 32KB にする`` () =
    for wram in [ 0x09uy; 0x90uy; 0x88uy ] do
        prgRamLength (nes2 1 0x02uy wram) |> should equal 32768
        prgRamLength (nes2 155 0x02uy wram) |> should equal 32768

    for wram in [ 0x08uy; 0x80uy; 0x77uy; 0x0Auy; 0x99uy ] do
        prgRamLength (nes2 1 0x02uy wram) |> should equal 8192
        prgRamLength (nes2 155 0x02uy wram) |> should equal 8192

    prgRamLength (nes2 4 0x02uy 0x09uy) |> should equal 8192

[<Fact>]
let ``INes は mapper 153 の battery SRAM を 0xFF で power-on する`` () =
    // 出典: NESdev INES_Mapper_153。ファミコンジャンプII は SRAM が全部 0 だと初期化で暴走する。
    // mapper 153 = 0x99。下位の 9 は flags6 の bit 7-4、上位の 9 は flags7 の bit 7-4
    match INes.parse (minimalInes 0x90uy 0x90uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 153
        cart.PrgRam.Length |> should equal (8 * 1024)
        cart.PrgRam |> Array.forall (fun b -> b = 0xFFuy) |> should equal true

[<Fact>]
let ``INes は CHR サイズが 0 のとき CHR-RAM マーカーを使う`` () =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           0x01uy // 16KB PRG
           0x00uy // CHR 0 → CHR-RAM
           0x00uy
           0x00uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    let data = Array.append header (Array.zeroCreate<byte> (16 * 1024))

    match INes.parse data with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.ChrBanks |> should equal 0
        cart.ChrRom.Length |> should equal 0

[<Fact>]
let ``INes は nestest.nes のヘッダをパースする`` () =
    let path = NestestRunner.nestestRomPath ()
    System.IO.File.Exists path |> should equal true

    match INes.loadFile path with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 0
        cart.PrgRom.Length |> should equal (16 * 1024)
        cart.ChrRom.Length |> should equal (8 * 1024)
