module FsNes.Core.Tests.Unit.Cartridge.HeaderOverrideTests

open System.IO
open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// iNES ヘッダーが実カートと違う ROM を、中身の CRC32 で見分けて直す

// 16KB PRG + 8KB CHR の最小 iNES（全ゼロ content）。flags6 でヘッダミラーを差し替える。
let private minimalInes (flags6: byte) =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           0x01uy // 16KB PRG
           0x01uy // 8KB CHR
           flags6
           0x00uy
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
let ``crc32 は標準ベクタ 123456789 を 0xCBF43926 にする`` () =
    HeaderOverride.crc32 (System.Text.Encoding.ASCII.GetBytes "123456789")
    |> should equal 0xCBF43926u

[<Fact>]
let ``crc32 は空列を 0 にする`` () =
    HeaderOverride.crc32 [||] |> should equal 0u

[<Fact>]
let ``crc32 は単一バイト 0x00 を 0xD202EF8D にする`` () =
    // CRC-32/ISO-HDLC の値
    HeaderOverride.crc32 [| 0x00uy |] |> should equal 0xD202EF8Du

[<Fact>]
let ``crc32 は 0..255 連結を 0x29058C73 にする`` () =
    // 高いビットの立つバイトを含むので、JS で signed int32 になる誤りも出る
    HeaderOverride.crc32 [| for i in 0..255 -> byte i |] |> should equal 0x29058C73u

[<Fact>]
let ``lookupMirror は Doraemon の content CRC32 を Vertical に補正する`` () =
    HeaderOverride.lookupMirror 0xBDE3AE9Bu |> should equal (Some Vertical)

[<Fact>]
let ``lookupMirror は未登録ハッシュに None を返す`` () =
    HeaderOverride.lookupMirror 0x00000000u
    |> should equal (None: NametableMirror option)

[<Fact>]
let ``lookupMapper は Punch-Out(Gold) の content CRC32 を mapper9 に補正する`` () =
    // Punch-Out!! (Japan) (Gold)。ヘッダーは mapper 10（MMC4）、実体は MMC2
    HeaderOverride.lookupMapper 0x84382231u |> should equal (Some 9)

[<Fact>]
let ``lookupMapper は Valkyrie no Bouken の content CRC32 を mapper206 に補正する`` () =
    // ワルキューレの冒険 (Japan)。ヘッダーは mapper 4（MMC3）、実体は Namcot 108。MMC3 だと描画が崩れる
    HeaderOverride.lookupMapper 0xC6ADD8C5u |> should equal (Some 206)

[<Fact>]
let ``lookupMapper は まじかるタルるートくん 1 / 2 の content CRC32 を mapper159 に補正する`` () =
    // ヘッダーは mapper 16、実体は LZ93D50 + 24C01。24C02 として組むと EEPROM が ACK を返さず起動しない
    HeaderOverride.lookupMapper 0xDCB972CEu |> should equal (Some 159)
    HeaderOverride.lookupMapper 0xB7F28915u |> should equal (Some 159)

[<Fact>]
let ``lookupMapper は SD ガンダム外伝 ナイトガンダム物語 の content CRC32 を mapper159 に補正する`` () =
    // 24C02 として組むと、LDA $7F00 / AND #$10 / BNE で EEPROM の ACK を待って止まる
    HeaderOverride.lookupMapper 0xE170404Cu |> should equal (Some 159)

[<Fact>]
let ``lookupMapper は 爆笑!!人生劇場 3 の content CRC32 を mapper48 に補正する`` () =
    // ヘッダーは mapper 33、実体は Taito TC0690。33 だと IRQ の $C000 が PRG に化け、スプライト 0 ヒット待ちで止まる
    HeaderOverride.lookupMapper 0xAEBD6549u |> should equal (Some 48)

[<Fact>]
let ``lookupMapper は Doraemon(mirror のみ bad)に None を返す`` () =
    HeaderOverride.lookupMapper 0xBDE3AE9Bu |> should equal (None: int option)

[<Fact>]
let ``lookupMapper は未登録ハッシュに None を返す`` () =
    HeaderOverride.lookupMapper 0x00000000u |> should equal (None: int option)

// iNES 1.0 には submapper が無い。sub4 のレジスタは $6000-$7FFF、既定の sub5（LZ93D50）は $8000-$FFFF で、取り違えるとバンクが切り替わらない

[<Fact>]
let ``lookupSubmapper は Famicom Jump(初代) を sub4 に補正する`` () =
    HeaderOverride.lookupSubmapper 0xD343C66Au |> should equal (Some 4)

[<Fact>]
let ``lookupSubmapper は Dragon Ball 大魔王復活 を sub4 に補正する`` () =
    // sub5 だと PPUMASK が $00 のまま、一度も描かない
    HeaderOverride.lookupSubmapper 0x33B899C9u |> should equal (Some 4)

[<Fact>]
let ``lookupSubmapper は Dragon Ball 3 悟空伝 を sub4 に補正する`` () =
    // sub5 だと描画が 3 色で止まる
    HeaderOverride.lookupSubmapper 0xBFC7A2E9u |> should equal (Some 4)

[<Fact>]
let ``lookupSubmapper は DBZ III(sub5 が正しい ROM)に None を返す`` () =
    // sub4 にすると描かれなくなる
    HeaderOverride.lookupSubmapper 0xDC52BF0Cu |> should equal (None: int option)

[<Fact>]
let ``lookupMapper は Famicom Jump II を mapper153 に補正する`` () =
    // ヘッダーは mapper 16。そのままだと PRG の後半 256KB に届かず起動しない
    HeaderOverride.lookupMapper 0x3F15D20Du |> should equal (Some 153)

[<Fact>]
let ``Famicom Jump II は submapper 補正を持たない（mapper のみ bad）`` () =
    HeaderOverride.lookupSubmapper 0x3F15D20Du |> should equal (None: int option)

[<Fact>]
let ``lookupSubmapper は未登録ハッシュに None を返す`` () =
    HeaderOverride.lookupSubmapper 0x00000000u |> should equal (None: int option)

[<Fact>]
let ``submapper 補正エントリは mirror/mapper を変えない`` () =
    for crc in [ 0xD343C66Au; 0x33B899C9u; 0xBFC7A2E9u ] do
        HeaderOverride.lookupMirror crc |> should equal (None: NametableMirror option)
        HeaderOverride.lookupMapper crc |> should equal (None: int option)

[<Fact>]
let ``resolveMirror は未ヒット時に header の Horizontal を保つ`` () =
    HeaderOverride.resolveMirror [| 1uy; 2uy; 3uy |] [| 4uy; 5uy |] Horizontal
    |> should equal Horizontal

[<Fact>]
let ``resolveMirror は未ヒット時に header の Vertical を保つ`` () =
    HeaderOverride.resolveMirror [| 1uy; 2uy; 3uy |] [| 4uy; 5uy |] Vertical
    |> should equal Vertical

[<Fact>]
let ``resolveMapper は未ヒット時に header の mapper 番号を保つ`` () =
    HeaderOverride.resolveMapper [| 1uy; 2uy; 3uy |] [| 4uy; 5uy |] 4
    |> should equal 4

    HeaderOverride.resolveMapper [| 9uy; 8uy |] [| 7uy |] 66 |> should equal 66

[<Fact>]
let ``INes.parse は未登録 ROM の Horizontal ヘッダを変えない`` () =
    match INes.parse (minimalInes 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mirror |> should equal Horizontal

[<Fact>]
let ``INes.parse は未登録 ROM の Vertical ヘッダを変えない`` () =
    match INes.parse (minimalInes 0x01uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mirror |> should equal Vertical

[<Fact>]
let ``INes.parse は未登録 ROM の mapper 番号を変えない`` () =
    match INes.parse (minimalInes 0x00uy) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 0

[<Literal>]
let private DoraemonRom = "gxrom/Doraemon (Japan).nes"

// 環境変数が優先。無ければ samples/test-roms の下
[<RomFact(DoraemonRom, false, "FSNES_DORAEMON_ROM")>]
[<Trait("Category", "Rom")>]
let ``実 Doraemon は override で Vertical になる`` () =
    match INes.parse (File.ReadAllBytes(RomPresence.resolve "FSNES_DORAEMON_ROM" DoraemonRom)) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart ->
        cart.Header.Mapper |> should equal 66
        cart.Header.Mirror |> should equal Vertical

[<Literal>]
let private PunchOutRom = "mmc2/Punch-Out!! (Japan) (Gold Edition).nes"

[<RomFact(PunchOutRom, false, "FSNES_PUNCHOUT_ROM")>]
[<Trait("Category", "Rom")>]
let ``実 Punch-Out(Gold) は override で mapper9 になる`` () =
    match INes.parse (File.ReadAllBytes(RomPresence.resolve "FSNES_PUNCHOUT_ROM" PunchOutRom)) with
    | Error e -> failwith $"parse failed: {e}"
    | Ok cart -> cart.Header.Mapper |> should equal 9

[<Fact>]
let ``lookupMapper は Othello の content CRC32 を mapper185 に補正する`` () =
    // Othello (Japan)。ヘッダーは mapper 3（CNROM）、実体はコピープロテクト付きの 185。CNROM だと PPUMASK が $00 のまま描かない
    HeaderOverride.lookupMapper 0x87D7CAF0u |> should equal (Some 185)

[<Fact>]
let ``Othello はミラーを横に、submapper を 6 に補正する`` () =
    // ヘッダーの縦のままだと、タイトルの右端に緑の縦線が出る
    HeaderOverride.lookupMirror 0x87D7CAF0u |> should equal (Some Horizontal)
    HeaderOverride.lookupSubmapper 0x87D7CAF0u |> should equal (Some 6)

[<Fact>]
let ``resolveMapperC は Othello の header 3 を 185 に差し替える`` () =
    HeaderOverride.resolveMapperC 0x87D7CAF0u 3 |> should equal 185

[<Fact>]
let ``他の CNROM(3) は override に巻き込まれない`` () =
    // 185 に変えると、正しく動いている CNROM のゲームの描画が崩れる
    HeaderOverride.resolveMapperC 0xDEADBEEFu 3 |> should equal 3

[<Fact>]
let ``lookupMapper は Arkanoid II の content CRC32 を mapper152 に補正する`` () =
    // Arkanoid II (Japan)。ヘッダーは 70、実体は 1 画面ミラーを切り替える 152。70 だと画面の上に同じタイルが並ぶ。出典: NESdev INES_Mapper_152
    HeaderOverride.lookupMapper 0x0F141525u |> should equal (Some 152)

[<Fact>]
let ``Arkanoid II は mirror / submapper 補正を持たない（mapper のみ bad）`` () =
    HeaderOverride.lookupMirror 0x0F141525u |> should equal None
    HeaderOverride.lookupSubmapper 0x0F141525u |> should equal None

[<Fact>]
let ``lookupMapper は 聖闘士星矢 / ゲゲゲの鬼太郎 2 を mapper152 に補正する`` () =
    // 70 だと、聖闘士星矢はタイトルのロゴが崩れ、鬼太郎 2 はロゴが出ない
    HeaderOverride.lookupMapper 0x026C5FCAu |> should equal (Some 152)
    HeaderOverride.lookupMapper 0xBDA8F8E4u |> should equal (Some 152)

[<Fact>]
let ``lookupMapper は ポケットザウルス を mapper152 に補正する`` () =
    // 70 だとゲームが始まると下の POWER / SCORE の欄がタイルの破片になる。
    HeaderOverride.lookupMapper 0xB1A94B82u |> should equal (Some 152)

[<Fact>]
let ``resolveMapperC は Arkanoid II の header 70 を 152 に差し替える`` () =
    HeaderOverride.resolveMapperC 0x0F141525u 70 |> should equal 152
    // 未登録の mapper70 ROM は header 値のまま
    HeaderOverride.resolveMapperC 0xDEADBEEFu 70 |> should equal 70

[<Fact>]
let ``lookupMapper は スーパーゼビウス を mapper206 に補正する`` () =
    // 4（MMC3）だと地面と森が砂嵐のように崩れる。
    HeaderOverride.lookupMapper 0x7BB5664Fu |> should equal (Some 206)

[<Fact>]
let ``lookupMapper は ドンドコドン 2 を 48、イースIII を 118 に補正する`` () =
    // ドンドコドン 2 は nesdev wiki の INES Mapper 048 のゲームの一覧にある。
    // イースIII は 4 だと会社名が出ず、街が右端しか描かれない（118 は CHR バンクの bit7 でネームテーブルを選ぶ）。
    HeaderOverride.lookupMapper 0xA7B0536Cu |> should equal (Some 48)
    HeaderOverride.lookupMapper 0x37B62D04u |> should equal (Some 118)

[<Fact>]
let ``lookupMirror は エレベーターアクションを横、シティコネクションを縦に補正し、マッパーは変えない`` () =
    // 縦にスクロールするゲームは横ミラー、横にスクロールするゲームは縦ミラー（nesdev wiki の Mirroring）。
    HeaderOverride.lookupMirror 0xFCDACA80u |> should equal (Some Horizontal)
    HeaderOverride.lookupMirror 0x20F98977u |> should equal (Some Vertical)
    HeaderOverride.lookupMapper 0xFCDACA80u |> should equal None
    HeaderOverride.lookupMapper 0x20F98977u |> should equal None

/// 頭が prefix で、全体の CRC が target になる中身を作る。終わりの 4 バイトを計算で決める。
let private withCrc (target: uint32) (prefix: byte[]) =
    let mutable v = target ^^^ 0xFFFFFFFFu

    for _ in 1..32 do
        v <-
            if v >>> 31 = 1u then
                ((v ^^^ 0xEDB88320u) <<< 1) ||| 1u
            else
                v <<< 1

    let tail = v ^^^ HeaderOverride.crc32 prefix ^^^ 0xFFFFFFFFu
    Array.append prefix [| for i in 0..3 -> byte (tail >>> (8 * i)) |]

/// PRG 16 KB + CHR 8 KB。submapper が None なら iNES 1.0、Some なら NES 2.0 のヘッダ。
let private loadMapper (mapper: int) (crc: uint32) (submapper: int option) =
    let flags6 = byte ((mapper &&& 0x0F) <<< 4)

    let flags7, flags8 =
        match submapper with
        | None -> byte (mapper &&& 0xF0), 0uy
        | Some s -> byte (mapper &&& 0xF0) ||| 0x08uy, byte (s <<< 4)

    let header = [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy; flags6; flags7; flags8 |]

    let content = withCrc crc (Array.zeroCreate (0x6000 - 4))
    HeaderOverride.crc32 content |> should equal crc

    match INes.parse (Array.concat [ header; Array.zeroCreate 7; content ]) with
    | Ok cart -> cart.Header
    | Error e -> failwithf "読み込めない: %A" e

let private loadMapper78 = loadMapper 78

// CRC は nes20db の値。宇宙船コスモキャリアの原作と英訳版、Holy Diver の原作と英訳版。

[<Theory>]
[<InlineData(0x3D1C3137u)>]
[<InlineData(0xCDEBA71Eu)>]
let ``宇宙船コスモキャリアは、iNES 1.0 のヘッダなら submapper 1 になる`` (crc: uint32) =
    let header = loadMapper78 crc None
    header.Mapper |> should equal 78
    header.Submapper |> should equal (Some 1)

[<Theory>]
[<InlineData(0x3D1C3137u)>]
[<InlineData(0xCDEBA71Eu)>]
let ``宇宙船コスモキャリアでも、NES 2.0 のヘッダに書いた submapper は変えない`` (crc: uint32) =
    for submapper in 0..3 do
        (loadMapper78 crc (Some submapper)).Submapper |> should equal (Some submapper)

[<Theory>]
[<InlineData(0xBA51AC6Fu)>]
[<InlineData(0x564F7161u)>]
let ``Holy Diver は、iNES 1.0 のヘッダでも submapper を補わない`` (crc: uint32) =
    (loadMapper78 crc None).Submapper |> should equal None

[<Fact>]
let ``CRC で決める submapper は、NES 2.0 のヘッダより優先する`` () =
    (loadMapper78 0xF312D1DEu (Some 0)).Submapper |> should equal (Some 4)

// nes20db の mapper 19 のうち、N163 の音を使い submapper が 3 か 4 のゲーム
[<Theory>]
[<InlineData(0x96773F32u, 3)>]
[<InlineData(0x10C9A789u, 3)>]
[<InlineData(0x5746A461u, 3)>]
[<InlineData(0x684B292Fu, 3)>]
[<InlineData(0x098C672Au, 3)>]
[<InlineData(0x9EDBE2E2u, 4)>]
let ``N163 の音の小さいゲームは、iNES 1.0 のヘッダなら submapper を補う`` (crc: uint32) (submapper: int) =
    let header = loadMapper 19 crc None
    header.Mapper |> should equal 19
    header.Submapper |> should equal (Some submapper)
    (loadMapper 19 crc (Some 5)).Submapper |> should equal (Some 5)
