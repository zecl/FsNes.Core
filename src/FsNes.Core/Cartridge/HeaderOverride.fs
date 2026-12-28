namespace FsNes.Core.Cartridge

open FsNes.Core.Ppu

module HeaderOverride =

    let private crc32Table =
        Array.init 256 (fun n ->
            let mutable c = uint32 n

            for _ in 0..7 do
                c <-
                    if c &&& 1u <> 0u then
                        0xEDB88320u ^^^ (c >>> 1)
                    else
                        c >>> 1

            c)

    let crc32 (data: byte[]) : uint32 =
        let mutable crc = 0xFFFFFFFFu

        for b in data do
            crc <- (crc >>> 8) ^^^ crc32Table.[int ((crc ^^^ uint32 b) &&& 0xFFu)]

        crc ^^^ 0xFFFFFFFFu

    type private Entry =
        { Crc32: uint32
          Mirror: NametableMirror option
          Mapper: int option
          Submapper: int option
          Comment: string }

    let private overrides: Entry list =
        [ { Crc32 = 0xBDE3AE9Bu
            Mirror = Some Vertical
            Mapper = None
            Submapper = None
            Comment = "Doraemon (Japan) GxROM bad-header mirror" }
          { Crc32 = 0x84382231u
            Mirror = None
            Mapper = Some 9
            Submapper = None
            Comment = "Punch-Out!! (Japan)(Gold) header mapper10 だが実体 MMC2(9)" }
          { Crc32 = 0xD343C66Au
            Mirror = None
            Mapper = None
            Submapper = Some 4
            Comment = "Famicom Jump (Japan) は Bandai FCG-2(sub4)・$6000 帯 (Jump I)" }
          { Crc32 = 0x33B899C9u
            Mirror = None
            Mapper = None
            Submapper = Some 4
            Comment = "Dragon Ball - Daimaou Fukkatsu (Japan) は Bandai FCG-1/2(sub4)・$6000 帯" }
          { Crc32 = 0xBFC7A2E9u
            Mirror = None
            Mapper = None
            Submapper = Some 4
            Comment = "Dragon Ball 3 - Gokuu Den (Japan)(Rev 1) は Bandai FCG-1/2(sub4)・$6000 帯" }
          { Crc32 = 0x3F15D20Du
            Mirror = None
            Mapper = Some 153
            Submapper = None
            Comment = "Famicom Jump II (Japan) header mapper16 だが実体 mapper153(LZ93D50+SRAM)" }
          { Crc32 = 0xDCB972CEu
            Mirror = None
            Mapper = Some 159
            Submapper = None
            Comment = "Magical Taruruuto-kun (Japan)(Rev 1) header mapper16 だが実体 mapper159(LZ93D50+24C01)" }
          { Crc32 = 0xB7F28915u
            Mirror = None
            Mapper = Some 159
            Submapper = None
            Comment = "Magical Taruruuto-kun 2 (Japan) header mapper16 だが実体 mapper159(LZ93D50+24C01)" }
          { Crc32 = 0xE170404Cu
            Mirror = None
            Mapper = Some 159
            Submapper = None
            Comment =
              "SD Gundam Gaiden - Knight Gundam Monogatari (Japan) header mapper16 だが実体 mapper159(LZ93D50+24C01)" }
          { Crc32 = 0xAEBD6549u
            Mirror = None
            Mapper = Some 48
            Submapper = None
            Comment = "Bakushou!! Jinsei Gekijou 3 (Japan) header mapper33 だが実体 mapper48(Taito TC0690)" }
          { Crc32 = 0x0C47946Du
            Mirror = None
            Mapper = Some 210
            Submapper = Some 1
            Comment = "Chibi Maruko-chan - Uki Uki Shopping (Japan) header mapper19 だが実体 mapper210(Namco 175)" }
          { Crc32 = 0x1DC0F740u
            Mirror = None
            Mapper = Some 210
            Submapper = Some 2
            Comment = "Wagyan Land 2 (Japan) header mapper19 だが実体 mapper210(Namco 340)" }
          { Crc32 = 0xC6ADD8C5u
            Mirror = None
            Mapper = Some 206
            Submapper = None
            Comment = "Valkyrie no Bouken (Japan) header mapper4 だが実体 Namcot108(206)" }
          { Crc32 = 0x7678F1D5u
            Mirror = None
            Mapper = Some 207
            Submapper = None
            Comment = "Fudou Myouou Den (Japan) header mapper80 だが実体 mapper207(Taito X1-005 alt NT)" }
          { Crc32 = 0x87D7CAF0u
            Mirror = Some Horizontal
            Mapper = Some 185
            Submapper = Some 6
            Comment = "Othello (Japan) header mapper3 だが実体 mapper185(CNROM+protect)。header の縦ミラーだとタイトルの右端に縦線が出るので横" }
          { Crc32 = 0x0F141525u
            Mirror = None
            Mapper = Some 152
            Submapper = None
            Comment = "Arkanoid II (Japan) header mapper70 だが実体 mapper152(1画面ミラー制御)" }
          { Crc32 = 0x026C5FCAu
            Mirror = None
            Mapper = Some 152
            Submapper = None
            Comment = "Saint Seiya - Ougon Densetsu (Japan) header mapper70 だが実体 mapper152" }
          { Crc32 = 0xBDA8F8E4u
            Mirror = None
            Mapper = Some 152
            Submapper = None
            Comment = "Gegege no Kitarou 2 (Japan) header mapper70 だが実体 mapper152" }
          { Crc32 = 0xB1A94B82u
            Mirror = None
            Mapper = Some 152
            Submapper = None
            Comment =
              "Pocket Zaurus - Juu Ouken no Nazo (Japan) header mapper70 だが 1 画面ミラーを切り替える mapper152。70 だと下の POWER / SCORE の欄が崩れる" }
          { Crc32 = 0x7BB5664Fu
            Mirror = None
            Mapper = Some 206
            Submapper = None
            Comment = "Super Xevious - Gump no Nazo (Japan) header mapper4 だが実体 Namcot108(206)" }
          { Crc32 = 0xA7B0536Cu
            Mirror = None
            Mapper = Some 48
            Submapper = None
            Comment =
              "Don Doko Don 2 (Japan) header mapper33 だが Taito TC0690 の mapper48（nesdev wiki の INES Mapper 048 のゲームの一覧にある）" }
          { Crc32 = 0x37B62D04u
            Mirror = None
            Mapper = Some 118
            Submapper = None
            Comment =
              "Ys III - Wanderers from Ys (Japan) header mapper4 だが CHR バンクの bit7 でネームテーブルを選ぶ mapper118(TKSROM)。4 だと街が右端しか描かれない" }
          { Crc32 = 0xFCDACA80u
            Mirror = Some Horizontal
            Mapper = None
            Submapper = None
            Comment = "Elevator Action (Japan) header 縦ミラーだが、縦にスクロールするので横ミラー（nesdev wiki の Mirroring）" }
          { Crc32 = 0x20F98977u
            Mirror = Some Vertical
            Mapper = None
            Submapper = None
            Comment = "City Connection (Japan) header 横ミラーだが、横にスクロールするので縦ミラー（nesdev wiki の Mirroring）" }
          { Crc32 = 0xD1691028u
            Mirror = None
            Mapper = Some 154
            Submapper = None
            Comment = "Devil Man (Japan) header mapper88 だが実体 mapper154(NAMCOT-3453)" }
          { Crc32 = 0xF312D1DEu
            Mirror = None
            Mapper = None
            Submapper = Some 4
            Comment = "mmc3_irq_tests 5.MMC3_rev_A は MMC3A の IRQ を確かめる ROM（iNES のヘッダでは版を書けない）" }
          { Crc32 = 0xA512BDF6u
            Mirror = None
            Mapper = None
            Submapper = Some 1
            Comment = "mmc3_test 6-MMC6 は MMC6 の IRQ を確かめる ROM（iNES のヘッダでは版を書けない）" }
          { Crc32 = 0x633AFE6Fu
            Mirror = None
            Mapper = None
            Submapper = Some 4
            Comment = "mmc3_test_2 6-MMC3_alt は MMC3A と同じ IRQ を確かめる ROM（iNES のヘッダでは版を書けない）" } ]

    let private lookup (contentCrc32: uint32) : Entry option =
        overrides |> List.tryFind (fun e -> e.Crc32 = contentCrc32)

    let lookupMirror (contentCrc32: uint32) : NametableMirror option =
        lookup contentCrc32 |> Option.bind (fun e -> e.Mirror)

    let lookupMapper (contentCrc32: uint32) : int option =
        lookup contentCrc32 |> Option.bind (fun e -> e.Mapper)

    let lookupSubmapper (contentCrc32: uint32) : int option =
        lookup contentCrc32 |> Option.bind (fun e -> e.Submapper)

    let private ines1Submappers: (uint32 * int) list =
        [ 0x3D1C3137u, 1
          0xCDEBA71Eu, 1
          0x96773F32u, 3
          0x10C9A789u, 3
          0x5746A461u, 3
          0x684B292Fu, 3
          0x098C672Au, 3
          0x9EDBE2E2u, 4 ]

    let lookupInes1Submapper (contentCrc32: uint32) : int option =
        ines1Submappers
        |> List.tryPick (fun (crc, submapper) -> if crc = contentCrc32 then Some submapper else None)

    let contentCrc32 (prgRom: byte[]) (chrRom: byte[]) : uint32 = crc32 (Array.append prgRom chrRom)

    let private hyperShotRoms: uint32 list = [ 0x980BE936u ]

    let hasHyperShotC (contentCrc: uint32) : bool =
        hyperShotRoms |> List.contains contentCrc

    let hasHyperShot (prgRom: byte[]) (chrRom: byte[]) : bool =
        hasHyperShotC (contentCrc32 prgRom chrRom)

    let private zapperRoms: uint32 list = [ 0x24598791u; 0xFF24D794u; 0x5112DC21u ]

    let hasZapperC (contentCrc: uint32) : bool = zapperRoms |> List.contains contentCrc

    let hasZapper (prgRom: byte[]) (chrRom: byte[]) : bool = hasZapperC (contentCrc32 prgRom chrRom)

    let private famicomPaddleRoms: uint32 list = [ 0x0F141525u ]

    let hasFamicomPaddleC (contentCrc: uint32) : bool =
        famicomPaddleRoms |> List.contains contentCrc

    let hasFamicomPaddle (prgRom: byte[]) (chrRom: byte[]) : bool =
        hasFamicomPaddleC (contentCrc32 prgRom chrRom)

    let private familyKeyboardRoms: uint32 list = [ 0xF7606810u ]

    let hasFamilyKeyboardC (contentCrc: uint32) : bool =
        familyKeyboardRoms |> List.contains contentCrc

    let hasFamilyKeyboard (prgRom: byte[]) (chrRom: byte[]) : bool =
        hasFamilyKeyboardC (contentCrc32 prgRom chrRom)

    let resolveMirrorC (contentCrc: uint32) (headerMirror: NametableMirror) : NametableMirror =
        match lookupMirror contentCrc with
        | Some m -> m
        | None -> headerMirror

    let resolveMapperC (contentCrc: uint32) (headerMapper: int) : int =
        match lookupMapper contentCrc with
        | Some m -> m
        | None -> headerMapper

    let resolveSubmapper (prgRom: byte[]) (chrRom: byte[]) : int option =
        lookupSubmapper (contentCrc32 prgRom chrRom)

    let resolveMirror (prgRom: byte[]) (chrRom: byte[]) (headerMirror: NametableMirror) : NametableMirror =
        resolveMirrorC (contentCrc32 prgRom chrRom) headerMirror

    let resolveMapper (prgRom: byte[]) (chrRom: byte[]) (headerMapper: int) : int =
        resolveMapperC (contentCrc32 prgRom chrRom) headerMapper
