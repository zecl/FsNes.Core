module FsNes.Core.Tests.Unit.Emulator.MapperSaveStateRoundTripTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// 島（可変島）は、State が持つ、中身が書き換わるオブジェクト（IRQ のカウンタ・拡張音源・CHR のラッチなど）。
// 元の State と復元した State を project で値に落として比べる。可変島は参照で比べる型なので、そのままでは必ず違う。
// DTO どうしを比べると、toDto が落とした欄は両方で既定値になって見つからない。
// match にワイルドカードを足さず、島の値も全部の欄を書く。case や欄が増えたとき、コンパイルエラーで気づくため

/// mapper 番号から代表の Cartridge を作る
let private mkCart (mapper: int) =
    { Header =
        { Mapper = mapper
          PrgBanks = 4
          ChrBanks = 8
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate<byte> (4 * 0x4000)
      ChrRom = Array.zeroCreate<byte> (8 * 0x2000)
      PrgRam = Array.zeroCreate<byte> 8192 }

/// Mapper.create が受け付ける全部の mapper 番号と、その State
let private allCases () =
    [ 0..255 ]
    |> List.choose (fun n -> Mapper.create (mkCart n) |> Option.map (fun state -> (n, state)))

// 初めの値のままだと、島の欄を落としても既定値に戻って緑になる。範囲の狭い欄（duty など）を壊さないよう、小さい値を使う

let private mutBytes (a: byte[]) =
    Array.init a.Length (fun i -> byte (1 + (i % 100)))

let private mutInts (a: int[]) =
    Array.init a.Length (fun i -> 1 + (i % 5))

let private mutBools (a: bool[]) =
    Array.init a.Length (fun i -> i % 2 = 0)

let private mutVrcIrq (irq: VrcIrq) =
    irq.Restore
        { Latch = 0x21uy
          Counter = 0x12uy
          Prescaler = 42
          Enabled = true
          CycleMode = true
          AckEnable = true
          Pending = true }

let private mutVrc6Audio (audio: Vrc6Audio) =
    audio.Restore
        { P1Enabled = true
          P1Mode = true
          P1Duty = 3
          P1Volume = 7
          P1Period = 0x123
          P1Timer = 11
          P1Step = 5
          P2Enabled = true
          P2Mode = true
          P2Duty = 2
          P2Volume = 9
          P2Period = 0x234
          P2Timer = 13
          P2Step = 6
          SawEnabled = true
          SawRate = 21
          SawPeriod = 0x345
          SawTimer = 17
          SawAccum = 33
          SawStep = 4
          SawHalf = true
          Halt = true
          FreqShift = 2 }

let private mutVrc7Audio (audio: Vrc7Audio) =
    let s = audio.FullSnapshot()

    audio.Restore
        { Custom = mutBytes s.Custom
          ChFnum = mutInts s.ChFnum
          ChBlock = mutInts s.ChBlock
          ChInst = mutInts s.ChInst
          ChVol = mutInts s.ChVol
          ChKeyOn = mutBools s.ChKeyOn
          ChSustain = mutBools s.ChSustain
          OpPhase = mutInts s.OpPhase
          OpEnv = mutInts s.OpEnv
          OpEgState = mutInts s.OpEgState
          ModFb0 = mutInts s.ModFb0
          ModFb1 = mutInts s.ModFb1
          Addr = 3
          Divider = 17
          Level = 5
          Silence = true }

/// 可変島を初めの値から動かす。島を持たない case は false を返す
let private mutateIslands (m: MapperState) : bool =
    match m with
    | Mmc2(_, latch)
    | Mmc4(_, latch) ->
        latch.Restore
            { Latch0 = Mmc2Latch.FE
              Latch1 = Mmc2Latch.FE
              Bank0FD = 3
              Bank0FE = 5
              Bank1FD = 7
              Bank1FE = 9 }

        true
    | Vrc(_, _, irq) ->
        mutVrcIrq irq
        true
    | Vrc3(_, irq) ->
        irq.Restore
            { Latch = 0x1234
              Counter = 0x0ABC
              Mode8 = true
              Enabled = true
              AckEnable = true
              Pending = true }

        true
    | Vrc6(_, _, irq, audio) ->
        mutVrcIrq irq
        mutVrc6Audio audio
        true
    | Vrc7(_, _, irq, audio) ->
        mutVrcIrq irq
        mutVrc7Audio audio
        true
    | Bandai(_, irq, eeprom) ->
        irq.Restore
            { Reload = 0x4321
              Counter = 0x1357
              Enabled = true
              Pending = true }

        let e = eeprom.FullSnapshot()

        eeprom.Restore
            { Memory = mutBytes e.Memory
              Phase = 3
              PhaseAfterAck = 3
              Shift = 0x5A
              BitCount = 4
              Address = 0x42
              WritePointer = 0x43
              PendingAddresses = [| 0x41; 0x42 |]
              PendingValues = [| 0x11uy; 0x22uy |]
              MasterAcked = true
              DriveLow = true
              PrevScl = 1
              PrevSda = 0 }

        true
    | Namco163(_, irq, audio) ->
        irq.Restore
            { Counter = 0x1FFF
              Enabled = true
              Pending = true }

        let a = audio.FullSnapshot()

        audio.Restore
            { SoundRam = mutBytes a.SoundRam
              SoundAddr = 0x21uy
              AutoInc = true
              UpdateChannel = 3
              UpdateTimer = 7
              ChannelOut = mutInts a.ChannelOut
              SoundDisable = true }

        true
    | Mmc5(_, rt, irq) ->
        rt.LoadExRam(mutBytes (rt.SnapshotExRam()))
        rt.RestoreMult(0x12uy, 0x34uy)

        irq.Restore
            { Compare = 99
              Enabled = true
              Pending = true }

        true
    | Jaleco(_, irq) ->
        irq.Restore
            { Reload = 0x2468
              Counter = 0x1357
              Enabled = true
              CounterMask = 0xFFF
              Pending = true }

        true
    | Sunsoft(_, irq, audio) ->
        irq.Restore
            { Counter = 0x3456
              CounterEnabled = true
              IrqEnabled = true
              Pending = true }

        let a = audio.FullSnapshot()

        audio.Restore
            { Registers = mutBytes a.Registers
              Select = 5
              WritesEnabled = false
              Prescaler = 9
              Tones =
                Array.map
                    (fun (t: Sunsoft5BTone) ->
                        { Counter = t.Counter + 3
                          High = not t.High })
                    a.Tones }

        true
    | Irem(_, irq) ->
        irq.Restore
            { Counter = 0x2345
              Reload = 0x6789
              Enabled = true
              Pending = true }

        true
    | Sunsoft3(_, irq) ->
        irq.Restore
            { Counter = 0x4567
              Latch = true
              Enabled = true
              Pending = true }

        true
    | OekaKids u ->
        u.Restore
            { PrgBank = 2
              OuterChr = 4
              InnerChr = 3
              LastAddr = 0x2345 }

        true
    // 可変島を持たない case
    | Nrom
    | Nsf _
    | Uxrom _
    | Un1rom _
    | Bnrom _
    | JalecoJf11 _
    | Axrom _
    | Cnrom _
    | Gxrom _
    | IremLrog017 _
    | Namco210 _
    | Colordreams _
    | Camerica _
    | Mmc1 _
    | Mmc1a _
    | Mmc3 _
    | TxSRom _
    | Vrc1 _
    | Namcot76 _
    | Namcot108 _
    | Namcot3425 _
    | Namco118 _
    | Namcot3453 _
    | TaitoX1005 _
    | Sunsoft4 _
    | TaitoTc0190 _
    | TaitoTc0690 _
    | JalecoJf13 _
    | IremG101 _
    | JalecoJfxx _
    | Sunsoft1 _
    | IremTamS1 _
    | CnromProtect _
    | Bandai74161 _
    | TaitoX1017 _
    | Uxrom180 _
    | JalecoJf17 _
    | JalecoJf19 _
    | JalecoJf16 _
    | Sunsoft2 _
    | Sunsoft89 _
    | Nina001 _
    | Cprom _
    | Bf9096 _
    | InlNsf _
    | Action52 _
    | Action53 _ -> false

/// 各 case の State を、DTO の既定値（mapperToDto の zero）と違う値にする。島は受け取った参照のまま。
/// 初めの値と同じでもよいが、DTO の既定値と同じだと、その欄を落としても見つからない。
/// { initial with ... } で書かない。全部の欄を書けば、欄が増えたときコンパイルエラーになる
let private seedNonDefault (m: MapperState) : MapperState =
    match m with
    | Nrom -> Nrom // 無状態＝seed 対象なし
    | Nsf _ ->
        Nsf
            { Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 9uy |]
              Chips = MapperNsf.chipsFor 0x31uy }
    | OekaKids u -> OekaKids u // 状態は島だけ（mutateIslands が倒す）
    | Uxrom _ -> Uxrom { PrgBank = 5 }
    | Un1rom _ -> Un1rom { PrgBank = 5 }
    | Bnrom _ ->
        Bnrom
            { PrgBank = 5
              ChrBank0 = 0
              ChrBank1 = 0 }
    | JalecoJf11 _ -> JalecoJf11 { PrgBank = 2; ChrBank = 9 }
    | Axrom _ -> Axrom { Bank = 6 }
    | Cnrom _ -> Cnrom { ChrBank = 7 }
    | Gxrom _ -> Gxrom { PrgBank = 2; ChrBank = 3 }
    | IremLrog017 _ -> IremLrog017 { PrgBank = 2; ChrBank = 3 }
    | Namco210 _ ->
        Namco210
            { Variant = Mapper210.Namco340
              Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
              Prg = [| 2uy; 3uy; 4uy |]
              Mirror = SingleScreenUpper
              RamEnabled = true }
    | Colordreams _ -> Colordreams { PrgBank = 2; ChrBank = 3 }
    | Camerica _ -> Camerica { PrgBank = 4 }
    | Mmc1 _ ->
        Mmc1
            { ShiftReg = 0x15uy
              ShiftCount = 3
              Control = 0x1Fuy
              ChrBank0 = 0x11uy
              ChrBank1 = 0x0Auy
              PrgBank = 0x07uy
              // 命令の中だけで生きる値なのでセーブに載らない。true にすると復元後と必ず違う
              IgnoreNextWrite = false }
    | Mmc1a _ ->
        Mmc1a
            { ShiftReg = 0x15uy
              ShiftCount = 3
              Control = 0x1Fuy
              ChrBank0 = 0x11uy
              ChrBank1 = 0x0Auy
              PrgBank = 0x17uy
              IgnoreNextWrite = false }
    | Mmc3 s ->
        Mmc3
            { BankSelect = 0x27uy
              Banks = mutBytes s.Banks
              Mirror = Vertical
              PrgRamProtect = 0x40uy }
    | TxSRom s ->
        TxSRom
            { BankSelect = 0x36uy
              Banks = mutBytes s.Banks
              Mirror = Vertical
              PrgRamProtect = 0x80uy }
    | Mmc2(_, latch) -> Mmc2({ PrgBank = 5; Mirror = Vertical }, latch)
    | Mmc4(_, latch) -> Mmc4({ PrgBank = 6; Mirror = Vertical }, latch)
    | Vrc(s, v, irq) ->
        // Variant は mapper 番号から variantFor で戻る値なので、替えない
        Vrc(
            { PrgLow = 3
              PrgHigh = 5
              Chr = mutInts s.Chr
              Mirror = Vertical
              PrgSwap = true
              WramBit = true },
            v,
            irq
        )
    | Vrc1 _ ->
        Vrc1
            { Prg8000 = 1
              PrgA000 = 2
              PrgC000 = 3
              Chr0 = 4
              Chr1 = 5
              Mirror = Vertical }
    | Vrc3(_, irq) -> Vrc3({ Prg16 = 3 }, irq)
    | Vrc6(s, v, irq, audio) ->
        Vrc6(
            { Prg16 = 2
              Prg8 = 3
              Chr = mutInts s.Chr
              Banking = 0x97uy },
            v,
            irq,
            audio
        )
    | Vrc7(s, v, irq, audio) ->
        Vrc7(
            { Prg0 = 1
              Prg1 = 2
              Prg2 = 3
              Chr = mutInts s.Chr
              Mirror = Vertical
              PrgRamEnable = true },
            v,
            irq,
            audio
        )
    | Bandai(s, irq, eeprom) ->
        Bandai(
            { Prg16 = 4
              Chr = mutInts s.Chr
              Mirror = Vertical
              // Variant は mapper 番号ごとに create が決める値なので、替えない
              Variant = s.Variant
              // DTO の既定が false なので true にする
              PrgRam = true },
            irq,
            eeprom
        )
    | Namcot76 s ->
        Namcot76
            { BankSelect = 0x05uy
              Banks = mutBytes s.Banks }
    | Namcot108 s ->
        Namcot108
            { BankSelect = 0x06uy
              Banks = mutBytes s.Banks }
    | Namcot3425 s ->
        Namcot3425
            { BankSelect = 0x03uy
              Banks = mutBytes s.Banks }
    | Namco118 s ->
        Namco118
            { BankSelect = 0x04uy
              Banks = mutBytes s.Banks }
    | Namcot3453(s, _) ->
        Namcot3453(
            { BankSelect = 0x04uy
              Banks = mutBytes s.Banks },
            true
        )
    | Namco163(s, irq, audio) ->
        Namco163(
            { Chr = mutBytes s.Chr
              Nt = mutBytes s.Nt
              Prg = mutBytes s.Prg },
            irq,
            audio
        )
    | Mmc5(s, rt, irq) ->
        Mmc5(
            { PrgMode = 1 // initial=3
              ChrMode = 2 // initial=3
              ExRamMode = 1
              PrgRamBank = 3
              PrgBanks = mutBytes s.PrgBanks // initial は末尾 0xFF
              ChrBanks = mutInts s.ChrBanks
              ChrBgBanks = mutInts s.ChrBgBanks
              ChrBgLast = true
              ChrUpper = 2
              NtMapping = 0x1Buy
              FillTile = 0x33uy
              FillAttr = 0x02uy
              RamProtect1 = 0x02uy
              RamProtect2 = 0x01uy },
            rt,
            irq
        )
    | Jaleco(s, irq) ->
        Jaleco(
            { Prg = mutInts s.Prg
              Chr = mutInts s.Chr
              Mirror = Vertical },
            irq
        )
    | Sunsoft(s, irq, audio) ->
        Sunsoft(
            { Command = 5
              Chr = mutBytes s.Chr
              Prg = mutBytes s.Prg
              WorkRam = 0xC1uy
              Mirror = 2 },
            irq,
            audio
        )
    | Irem(s, irq) ->
        Irem(
            { Prg = mutBytes s.Prg // initial=[0;1;0xFE]
              Chr = mutBytes s.Chr
              Mirror = 1 },
            irq
        )
    | TaitoX1005 s ->
        TaitoX1005
            { Prg = mutBytes s.Prg
              Chr2K = mutBytes s.Chr2K
              Chr1K = mutBytes s.Chr1K
              Mirror = Vertical
              RamPermission = 0xA3uy }
    | Sunsoft4 s ->
        Sunsoft4
            { Chr = mutBytes s.Chr
              Nt = mutBytes s.Nt
              PrgBank = 0x05uy
              Mirror = 2uy
              UseChrNt = true
              PrgRam = true }
    | Sunsoft3(s, irq) ->
        Sunsoft3(
            { Chr = mutBytes s.Chr
              PrgBank = 3uy
              Mirror = 2uy },
            irq
        )
    | TaitoTc0190 s ->
        TaitoTc0190
            { Prg = mutBytes s.Prg
              Chr2K = mutBytes s.Chr2K
              Chr1K = mutBytes s.Chr1K
              Mirror = Vertical }
    | TaitoTc0690 s ->
        TaitoTc0690
            { Prg = mutBytes s.Prg
              Chr2K = mutBytes s.Chr2K
              Chr1K = mutBytes s.Chr1K
              Mirror = Vertical }
    | JalecoJf13 _ -> JalecoJf13 { PrgBank = 2; ChrBank = 3 }
    | IremG101 s ->
        IremG101
            { Prg = mutBytes s.Prg
              Chr = mutBytes s.Chr
              Mode = 1
              Mirror = Vertical }
    | JalecoJfxx _ -> JalecoJfxx { ChrBank = 2 }
    | Sunsoft1 _ -> Sunsoft1 { ChrLo = 3; ChrHi = 6 } // initial は ChrHi=4
    | IremTamS1 _ -> IremTamS1 { PrgBank = 5; Mirror = Vertical }
    // ChrEnabled は DTO の既定が false なので true にする
    | CnromProtect _ ->
        CnromProtect
            { ChrBank = 2
              ChrEnabled = true
              LockedReads = 1 }
    | Bandai74161 _ ->
        Bandai74161
            { PrgBank = 3
              ChrBank = 5
              ScreenB = true
              Variant = Mapper70.MirrorControl }
    | TaitoX1017 s ->
        TaitoX1017
            { Chr = mutBytes s.Chr
              ChrMode = 1
              Mirror = Vertical
              RamPerm = mutBytes s.RamPerm
              Prg = mutBytes s.Prg }
    | Uxrom180 _ -> Uxrom180 { PrgBank = 5 }
    | JalecoJf17 _ ->
        JalecoJf17
            { PrgBank = 3
              ChrBank = 5
              PrgFlag = true
              ChrFlag = true }
    | JalecoJf19 _ ->
        JalecoJf19
            { PrgBank = 11
              ChrBank = 5
              PrgFlag = true
              ChrFlag = true }
    | JalecoJf16 _ ->
        JalecoJf16
            { PrgBank = 3
              ChrBank = 5
              Mirror = Vertical }
    // ChrEnabled は DTO の既定が false なので true にする
    | Sunsoft2 _ -> Sunsoft2 { PrgBank = 3; ChrEnabled = true }
    | Sunsoft89 _ ->
        Sunsoft89
            { PrgBank = 3
              ChrBank = 11
              ScreenB = true }
    | Nina001 _ ->
        Nina001
            { PrgBank = 1
              ChrBank0 = 2
              ChrBank1 = 3 }
    | Cprom _ -> Cprom { ChrBank = 2 }
    | Bf9096 _ -> Bf9096 { Block = 2; Page = 3 }
    | InlNsf _ -> InlNsf { Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 9uy |] }
    | Action52 _ ->
        Action52
            { Chip = 3
              Page = 5
              SameBank = true
              ChrBank = 9
              Mirror = Vertical }
    | Action53 _ ->
        Action53
            { Select = 0x81
              ChrBank = 2
              Inner = 5
              Mode = 0x2F
              Outer = 0x13 }

/// 比べるための射影。先頭は case 名。可変島は FullSnapshot() などで値に落とす
let private project (m: MapperState) : objnull list =
    match m with
    | Nrom -> [ box "Nrom" ]
    | Nsf s -> [ box "Nsf"; box (List.ofArray s.Banks); box (MapperNsf.flagsOf s.Chips) ]
    | Uxrom s -> [ box "Uxrom"; box s ]
    | Un1rom s -> [ box "Un1rom"; box s ]
    | Bnrom s -> [ box "Bnrom"; box s ]
    | JalecoJf11 s -> [ box "JalecoJf11"; box s ]
    | Axrom s -> [ box "Axrom"; box s ]
    | Cnrom s -> [ box "Cnrom"; box s ]
    | Gxrom s -> [ box "Gxrom"; box s ]
    | IremLrog017 s -> [ box "IremLrog017"; box s ]
    | Namco210 s -> [ box "Namco210"; box s ]
    | Colordreams s -> [ box "Colordreams"; box s ]
    | Camerica s -> [ box "Camerica"; box s ]
    | Mmc1 s -> [ box "Mmc1"; box s ]
    | Mmc1a s -> [ box "Mmc1a"; box s ]
    | Mmc3 s -> [ box "Mmc3"; box s ]
    | TxSRom s -> [ box "TxSRom"; box s ]
    | Mmc2(s, latch) -> [ box "Mmc2"; box s; box (latch.FullSnapshot()) ]
    | Mmc4(s, latch) -> [ box "Mmc4"; box s; box (latch.FullSnapshot()) ]
    | Vrc(s, v, irq) -> [ box "Vrc"; box s; box v; box (irq.FullSnapshot()) ]
    | Vrc1 s -> [ box "Vrc1"; box s ]
    | Vrc3(s, irq) -> [ box "Vrc3"; box s; box (irq.FullSnapshot()) ]
    | Vrc6(s, v, irq, audio) ->
        [ box "Vrc6"
          box s
          box v
          box (irq.FullSnapshot())
          box (audio.FullSnapshot()) ]
    | Vrc7(s, v, irq, audio) ->
        [ box "Vrc7"
          box s
          box v
          box (irq.FullSnapshot())
          box (audio.FullSnapshot()) ]
    | Bandai(s, irq, eeprom) -> [ box "Bandai"; box s; box (irq.FullSnapshot()); box (eeprom.FullSnapshot()) ]
    | Namcot76 s -> [ box "Namcot76"; box s ]
    | Namcot108 s -> [ box "Namcot108"; box s ]
    | Namcot3425 s -> [ box "Namcot3425"; box s ]
    | Namco118 s -> [ box "Namco118"; box s ]
    | Namcot3453(s, b) -> [ box "Namcot3453"; box s; box b ]
    | Namco163(s, irq, audio) -> [ box "Namco163"; box s; box (irq.FullSnapshot()); box (audio.FullSnapshot()) ]
    | Mmc5(s, rt, irq) ->
        [ box "Mmc5"
          box s
          box (rt.SnapshotExRam())
          box rt.MultA
          box rt.MultB
          box (irq.FullSnapshot()) ]
    | Jaleco(s, irq) -> [ box "Jaleco"; box s; box (irq.FullSnapshot()) ]
    | Sunsoft(s, irq, audio) -> [ box "Sunsoft"; box s; box (irq.FullSnapshot()); box (audio.FullSnapshot()) ]
    | Irem(s, irq) -> [ box "Irem"; box s; box (irq.FullSnapshot()) ]
    | TaitoX1005 s -> [ box "TaitoX1005"; box s ]
    | Sunsoft4 s -> [ box "Sunsoft4"; box s ]
    | Sunsoft3(s, irq) -> [ box "Sunsoft3"; box s; box (irq.FullSnapshot()) ]
    | TaitoTc0190 s -> [ box "TaitoTc0190"; box s ]
    | TaitoTc0690 s -> [ box "TaitoTc0690"; box s ]
    | JalecoJf13 s -> [ box "JalecoJf13"; box s ]
    | IremG101 s -> [ box "IremG101"; box s ]
    | JalecoJfxx s -> [ box "JalecoJfxx"; box s ]
    | Sunsoft1 s -> [ box "Sunsoft1"; box s ]
    | IremTamS1 s -> [ box "IremTamS1"; box s ]
    | CnromProtect s -> [ box "CnromProtect"; box s ]
    | Bandai74161 s -> [ box "Bandai74161"; box s ]
    | TaitoX1017 s -> [ box "TaitoX1017"; box s ]
    | Uxrom180 s -> [ box "Uxrom180"; box s ]
    | JalecoJf17 s -> [ box "JalecoJf17"; box s ]
    | JalecoJf19 s -> [ box "JalecoJf19"; box s ]
    | JalecoJf16 s -> [ box "JalecoJf16"; box s ]
    | Sunsoft2 s -> [ box "Sunsoft2"; box s ]
    | Sunsoft89 s -> [ box "Sunsoft89"; box s ]
    | OekaKids u -> [ box "OekaKids"; box u.State ]
    | Nina001 s -> [ box "Nina001"; box s ]
    | Cprom s -> [ box "Cprom"; box s ]
    | Bf9096 s -> [ box "Bf9096"; box s ]
    | InlNsf s -> [ box "InlNsf"; box (List.ofArray s.Banks) ]
    | Action52 s -> [ box "Action52"; box s ]
    | Action53 s -> [ box "Action53"; box s ]

let private caseName (m: MapperState) = project m |> List.head |> string

[<Fact>]
let ``全 mapper case が mapperToDto → mapperFromDto の round-trip で状態を保存する`` () =
    let failures =
        allCases ()
        |> List.choose (fun (n, state) ->
            let seeded = seedNonDefault state
            mutateIslands seeded |> ignore
            let before = project seeded

            // MMC5 の背景用のバンクだけは、MapperDto でなくセーブの一番外側にある
            let restored =
                SaveState.mapperFromDto (SaveState.mapperToDto seeded)
                |> SaveState.withMmc5ChrBg (SaveState.mmc5ChrBgOf seeded)

            if project restored = before then
                None
            else
                Some(sprintf "mapper %d (%s)" n (caseName state)))

    failures |> should equal ([]: string list)

[<Fact>]
let ``島 mutate が実際に非デフォルト状態を作れている（テスト自身の有効性）`` () =
    let failures =
        allCases ()
        |> List.choose (fun (n, state) ->
            let before = project state

            if not (mutateIslands state) then None // 島を持たない case は対象外
            elif project state <> before then None
            else Some(sprintf "mapper %d (%s)" n (caseName state)))

    failures |> should equal ([]: string list)

[<Fact>]
let ``seedNonDefault が実際に初期状態と違う State を作れている（テスト自身の有効性）`` () =
    let failures =
        allCases ()
        |> List.choose (fun (n, state) ->
            let before = project state

            if caseName state = "Nrom" then None // 無状態＝seed 対象なし
            elif caseName state = "OekaKids" then None // 状態は島だけ
            elif project (seedNonDefault state) <> before then None
            else Some(sprintf "mapper %d (%s)" n (caseName state)))

    failures |> should equal ([]: string list)

[<Fact>]
let ``Bandai74161Variant の欄が無い古いセーブは Hardwired へ落ちる`` () =
    // 欄の無いセーブの代わりに、DTO の欄を 0 にする
    let state = Mapper.create (mkCart 152) |> Option.get

    let legacyDto =
        { SaveState.mapperToDto state with
            Bandai74161Variant = 0 }

    match SaveState.mapperFromDto legacyDto with
    | Bandai74161 s -> s.Variant |> should equal Mapper70.Hardwired
    | other -> failwithf "Bandai74161 が復元されるはずが %s だった" (caseName other)

[<Fact>]
let ``round-trip で見る mapper 番号と case の数が減っていない`` () =
    let cases = allCases ()

    // iNES の mapper 番号の数。1 つの case が複数の番号を受けるので、case の数とは違う
    cases.Length |> should be (greaterThan 40)

    // MapperState の case の数
    let distinctCases = cases |> List.map (snd >> caseName) |> List.distinct
    distinctCases.Length |> should be (greaterThan 40)

[<Fact>]
let ``可変島を持つ case 数が減っていない`` () =
    let islandCases =
        allCases ()
        |> List.filter (fun (_, state) -> mutateIslands state)
        |> List.map (snd >> caseName)
        |> List.distinct

    islandCases.Length |> should be (greaterThanOrEqualTo 14)
