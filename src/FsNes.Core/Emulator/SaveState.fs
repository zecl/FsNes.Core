namespace FsNes.Core.Emulator

open FsNes.Core.Apu
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Cpu
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator.SaveStateDto

#if !FABLE_COMPILER
open System
open System.IO
open System.Text.Json
open System.Security.Cryptography
#else
open Thoth.Json
#endif

module SaveState =


#if !FABLE_COMPILER
    let private hashRom (cart: Cartridge) : string =
        use sha = SHA256.Create()
        let combined = Array.append cart.PrgRom cart.ChrRom

        sha.ComputeHash combined
        |> Array.map (fun b -> b.ToString("x2"))
        |> String.concat ""
#else
    let private hashRom (cart: Cartridge) : string =
        FsNes.Core.Sha256.hex (Array.append cart.PrgRom cart.ChrRom)

    let private legacyHashRom (cart: Cartridge) : string =
        let combined = Array.append cart.PrgRom cart.ChrRom
        let mutable h = 2166136261u

        for b in combined do
            h <- (h ^^^ uint32 b) * 16777619u

        sprintf "fnv-%08x" h
#endif

    let mutable private lastHash: (Cartridge * string) option = None

    let romHash (cart: Cartridge) : string =
        match lastHash with
        | Some(c, h) when LanguagePrimitives.PhysicalEquality c cart -> h
        | _ ->
            let h = hashRom cart
            lastHash <- Some(cart, h)
            h


    let private latchToInt (l: Mmc2Latch.Latch) : int =
        match l with
        | Mmc2Latch.FD -> 0
        | Mmc2Latch.FE -> 1

    let private intToLatch (i: int) : Mmc2Latch.Latch =
        if i = 1 then Mmc2Latch.FE else Mmc2Latch.FD

    let chrLatchToDto (s: Mmc2Latch.State) : Mmc2LatchDto =
        { Latch0Int = latchToInt s.Latch0
          Latch1Int = latchToInt s.Latch1
          Bank0FD = s.Bank0FD
          Bank0FE = s.Bank0FE
          Bank1FD = s.Bank1FD
          Bank1FE = s.Bank1FE }

    let chrLatchFromDto (d: Mmc2LatchDto) : Mmc2Latch.State =
        { Latch0 = intToLatch d.Latch0Int
          Latch1 = intToLatch d.Latch1Int
          Bank0FD = d.Bank0FD &&& 0x1F
          Bank0FE = d.Bank0FE &&& 0x1F
          Bank1FD = d.Bank1FD &&& 0x1F
          Bank1FE = d.Bank1FE &&& 0x1F }


    let private takeBytes (n: int) (src: byte[]) : byte[] =
        let dst = Array.zeroCreate<byte> n
        Array.blit src 0 dst 0 (min n src.Length)
        dst

    let private takeBytesOrEmpty (n: int) (src: byte[]) : byte[] =
        if isNull (box src) then
            Array.zeroCreate<byte> n
        else
            takeBytes n src

    let private takeBytesOr (defaults: byte[]) (src: byte[]) : byte[] =
        let dst = Array.copy defaults
        Array.blit src 0 dst 0 (min dst.Length src.Length)
        dst

    let private takeIntsMasked (n: int) (mask: int) (src: int[]) : int[] =
        let dst = Array.zeroCreate<int> n
        Array.blit src 0 dst 0 (min n src.Length)

        for i in 0 .. n - 1 do
            dst.[i] <- dst.[i] &&& mask

        dst

    let mmc5ChrBgOf (mapper: MapperState) : int[] =
        match mapper with
        | Mmc5(s, _, _) -> Array.append s.ChrBgBanks [| if s.ChrBgLast then 1 else 0 |]
        | _ -> Array.empty

    let sunsoft5BWaveOf (mapper: MapperState) : int[] =
        match mapper with
        | Sunsoft(_, _, audio) -> audio.Wave()
        | _ -> Array.empty

    let mmc5AudioOf (mapper: MapperState) : int[] =
        match mapper with
        | Mmc5(_, rt, _) -> rt.Audio.Snapshot()
        | _ -> Array.empty

    let withMmc5ChrBg (kept: int[]) (mapper: MapperState) : MapperState =
        match mapper with
        | Mmc5(s, rt, irq) when not (isNull (box kept)) && kept.Length = 5 ->
            Mmc5(
                { s with
                    ChrBgBanks = takeIntsMasked 4 0xFF kept
                    ChrBgLast = kept.[4] <> 0 },
                rt,
                irq
            )
        | _ -> mapper

    let private mmc5StateFromDto (d: MapperDto) : Mapper5.State =
        { PrgMode = d.Mmc5PrgMode &&& 0x03
          ChrMode = d.Mmc5ChrMode &&& 0x03
          ExRamMode = d.Mmc5ExRamMode &&& 0x03
          PrgRamBank = d.Mmc5PrgRamBank &&& 0x7F
          PrgBanks = takeBytesOr Mapper5.initial.PrgBanks d.Mmc5PrgBanks
          ChrBanks = takeIntsMasked 8 0xFF d.Mmc5ChrBanks
          ChrBgBanks = Array.zeroCreate 4
          ChrBgLast = false
          ChrUpper = d.Mmc5ChrUpper &&& 0x03
          NtMapping = d.Mmc5NtMapping
          FillTile = d.Mmc5FillTile
          FillAttr = d.Mmc5FillAttr
          RamProtect1 = d.Mmc5RamProtect1
          RamProtect2 = d.Mmc5RamProtect2 }


    let private withMmc1 (kind: int) (s: Mapper1.State) (d: MapperDto) : MapperDto =
        { d with
            Kind = kind
            Mmc1ShiftReg = s.ShiftReg
            Mmc1ShiftCount = s.ShiftCount
            Mmc1Control = s.Control
            Mmc1ChrBank0 = s.ChrBank0
            Mmc1ChrBank1 = s.ChrBank1
            Mmc1PrgBank = s.PrgBank }

    let private mmc1StateFromDto (d: MapperDto) : Mapper1.State =
        { ShiftReg = d.Mmc1ShiftReg
          ShiftCount = d.Mmc1ShiftCount
          Control = d.Mmc1Control
          ChrBank0 = d.Mmc1ChrBank0
          ChrBank1 = d.Mmc1ChrBank1
          PrgBank = d.Mmc1PrgBank
          IgnoreNextWrite = false }

    let mapperToDto (m: MapperState) : MapperDto =
        let zero =
            { Kind = KindNrom
              UxromPrgBank = 0
              AxromBank = 0
              Mmc1ShiftReg = 0uy
              Mmc1ShiftCount = 0
              Mmc1Control = 0uy
              Mmc1ChrBank0 = 0uy
              Mmc1ChrBank1 = 0uy
              Mmc1PrgBank = 0uy
              Mmc3BankSelect = 0uy
              Mmc3Banks = Array.empty
              Mmc3MirrorInt = 0
              Mmc3PrgRamProtect = 0uy
              CnromChrBank = 0
              CnromProtectChrEnabled = false
              CnromProtectLockedReads = 0
              Action52SameBank = false
              Bandai74161ScreenB = false
              Bandai74161Variant = 0
              Sunsoft2ChrEnabled = false
              GxromPrgBank = 0
              GxromChrBank = 0
              Nina001Prg = 0
              Nina001Chr0 = 0
              Nina001Chr1 = 0
              ColordreamsPrgBank = 0
              ColordreamsChrBank = 0
              CamericaPrgBank = 0
              Bf9096Block = 0
              Bf9096Page = 0
              Mmc2PrgBank = 0
              Mmc2MirrorInt = 0
              Mmc4PrgBank = 0
              Mmc4MirrorInt = 0
              ChrLatch =
                { Latch0Int = 0
                  Latch1Int = 0
                  Bank0FD = 0
                  Bank0FE = 0
                  Bank1FD = 0
                  Bank1FE = 0 }
              VrcMapper = 0
              VrcPrgLow = 0
              VrcPrgHigh = 0
              VrcChr = Array.empty
              VrcMirrorInt = 0
              VrcPrgSwap = false
              VrcWramEnable = false
              Vrc6Mapper = 0
              Vrc6Prg16 = 0
              Vrc6Prg8 = 0
              Vrc6Chr = Array.empty
              Vrc6MirrorInt = 0
              Vrc6PrgRamEnable = false
              VrcIrq =
                { Latch = 0uy
                  Counter = 0uy
                  Prescaler = 0
                  Enabled = false
                  CycleMode = false
                  AckEnable = false
                  Pending = false }
              Vrc6Audio = Vrc6Audio().FullSnapshot()
              Vrc1Prg8000 = 0
              Vrc1PrgA000 = 0
              Vrc1PrgC000 = 0
              Vrc1Chr0 = 0
              Vrc1Chr1 = 0
              Vrc1MirrorInt = 0
              Vrc3Prg16 = 0
              Vrc3Irq = Vrc3Irq().FullSnapshot()
              BandaiPrg16 = 0
              BandaiChr = Array.empty
              BandaiMirrorInt = 0
              BandaiPrgRam = false
              BandaiIrq = BandaiFcgIrq().FullSnapshot()
              BandaiEeprom = SerialEeprom(C24C02).FullSnapshot()
              BandaiVariant = 0
              Namcot76BankSelect = 0uy
              Namcot76Banks = Array.empty
              Namcot108BankSelect = 0uy
              Namcot108Banks = Array.empty
              Namco163Chr = Array.empty
              Namco163Nt = Array.empty
              Namco163Prg = Array.empty
              Namco163Irq = Namco163Irq().FullSnapshot()
              Namco163Audio = Namco163Audio().FullSnapshot()
              Mmc5PrgMode = 0
              Mmc5ChrMode = 0
              Mmc5ExRamMode = 0
              Mmc5PrgRamBank = 0
              Mmc5PrgBanks = Array.empty
              Mmc5ChrBanks = Array.empty
              Mmc5ChrUpper = 0
              Mmc5NtMapping = 0uy
              Mmc5FillTile = 0uy
              Mmc5FillAttr = 0uy
              Mmc5RamProtect1 = 0uy
              Mmc5RamProtect2 = 0uy
              Mmc5ExRam = Array.empty
              Mmc5MultA = 0uy
              Mmc5MultB = 0uy
              Mmc5Irq = Mmc5Irq().FullSnapshot()
              Vrc7Prg0 = 0
              Vrc7Prg1 = 0
              Vrc7Prg2 = 0
              Vrc7Chr = Array.empty
              Vrc7MirrorInt = 0
              Vrc7PrgRamEnable = false
              Vrc7Audio = Vrc7Audio().FullSnapshot()
              JalecoPrg = Array.empty
              JalecoChr = Array.empty
              JalecoMirrorInt = 0
              JalecoIrq = JalecoSs88006Irq().FullSnapshot()
              SunsoftCommand = 0
              SunsoftChr = Array.empty
              SunsoftPrg = Array.empty
              SunsoftWorkRam = 0uy
              SunsoftMirror = 0
              SunsoftIrq = Fme7Irq().FullSnapshot()
              SunsoftAudio = Fme75BAudio().FullSnapshot()
              TaitoPrg = Array.empty
              TaitoChr2K = Array.empty
              TaitoChr1K = Array.empty
              TaitoMirrorInt = 0
              TaitoRamPermission = 0uy
              TaitoX1017ChrMode = 0
              TaitoX1017RamPerm = Array.empty
              IremPrg = Array.empty
              IremChr = Array.empty
              IremMirrorInt = 0
              IremG101Mode = 0
              IremIrq = IremH3001Irq().FullSnapshot()
              Sunsoft4Chr = Array.empty
              Sunsoft4Nt = Array.empty
              Sunsoft4PrgBank = 0uy
              Sunsoft4Mirror = 0uy
              Sunsoft4UseChrNt = false
              Sunsoft4PrgRam = false
              Sunsoft3Chr = Array.empty
              Sunsoft3PrgBank = 0uy
              Sunsoft3Mirror = 0uy
              Sunsoft3Irq = Sunsoft3Irq().FullSnapshot()
              JalecoJf17Chr = 0
              JalecoJf17PrgFlag = false
              JalecoJf17ChrFlag = false
              JalecoJf16Chr = 0 }

        match m with
        | Nrom -> { zero with Kind = KindNrom }
        | Nsf s ->
            { zero with
                Kind = KindNsf
                Mmc3Banks = Array.copy s.Banks
                UxromPrgBank = int (MapperNsf.flagsOf s.Chips) }
        | InlNsf s ->
            { zero with
                Kind = KindInlNsf
                Mmc3Banks = Array.copy s.Banks }
        | Un1rom s ->
            { zero with
                Kind = KindUn1rom
                UxromPrgBank = s.PrgBank }
        | Bnrom s ->
            { zero with
                Kind = KindBnrom
                UxromPrgBank = s.PrgBank }
        | JalecoJf11 s ->
            { zero with
                Kind = KindJalecoJf11
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.ChrBank }
        | Uxrom s ->
            { zero with
                Kind = KindUxrom
                UxromPrgBank = s.PrgBank }
        | Uxrom180 s ->
            { zero with
                Kind = KindUxrom180
                UxromPrgBank = s.PrgBank }
        | JalecoJf17 s ->
            { zero with
                Kind = KindJalecoJf17
                UxromPrgBank = s.PrgBank
                JalecoJf17Chr = s.ChrBank
                JalecoJf17PrgFlag = s.PrgFlag
                JalecoJf17ChrFlag = s.ChrFlag }
        | JalecoJf19 s ->
            { zero with
                Kind = KindJalecoJf19
                UxromPrgBank = s.PrgBank
                JalecoJf17Chr = s.ChrBank
                JalecoJf17PrgFlag = s.PrgFlag
                JalecoJf17ChrFlag = s.ChrFlag }
        | JalecoJf16 s ->
            { zero with
                Kind = KindJalecoJf16
                UxromPrgBank = s.PrgBank
                JalecoJf16Chr = s.ChrBank
                IremMirrorInt = mirrorToInt s.Mirror }
        | Sunsoft2 s ->
            { zero with
                Kind = KindSunsoft2
                UxromPrgBank = s.PrgBank
                Sunsoft2ChrEnabled = s.ChrEnabled }
        | Sunsoft89 s ->
            { zero with
                Kind = KindSunsoft89
                UxromPrgBank = s.PrgBank
                CnromChrBank = s.ChrBank
                Bandai74161ScreenB = s.ScreenB }
        | OekaKids u ->
            let s = u.State

            { zero with
                Kind = KindOekaKids
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.OuterChr
                UxromPrgBank = s.InnerChr
                CnromChrBank = s.LastAddr }
        | Nina001 s ->
            { zero with
                Kind = KindNina001
                Nina001Prg = s.PrgBank
                Nina001Chr0 = s.ChrBank0
                Nina001Chr1 = s.ChrBank1 }
        | Action52 s ->
            { zero with
                Kind = KindAction52
                UxromPrgBank = s.Page
                Mmc2PrgBank = s.Chip
                Action52SameBank = s.SameBank
                CnromChrBank = s.ChrBank
                IremMirrorInt = mirrorToInt s.Mirror }
        | Action53 s ->
            { zero with
                Kind = KindAction53
                GxromPrgBank = s.Select
                GxromChrBank = s.Mode
                UxromPrgBank = s.Inner
                Mmc2PrgBank = s.Outer
                CnromChrBank = s.ChrBank }
        | Axrom s ->
            { zero with
                Kind = KindAxrom
                AxromBank = s.Bank }
        | Cnrom s ->
            { zero with
                Kind = KindCnrom
                CnromChrBank = s.ChrBank }
        | Cprom s ->
            { zero with
                Kind = KindCprom
                CnromChrBank = s.ChrBank }
        | Gxrom s ->
            { zero with
                Kind = KindGxrom
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.ChrBank }
        | IremLrog017 s ->
            { zero with
                Kind = KindIremLrog017
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.ChrBank }
        | Namco210 s ->
            { zero with
                Kind = KindNamco210
                Namco163Chr = Array.copy s.Chr
                Namco163Prg = Array.copy s.Prg
                Mmc3MirrorInt = mirrorToInt s.Mirror
                VrcWramEnable = s.RamEnabled
                Bandai74161Variant = (if s.Variant = Mapper210.Namco340 then 1 else 0) }
        | Colordreams s ->
            { zero with
                Kind = KindColordreams
                ColordreamsPrgBank = s.PrgBank
                ColordreamsChrBank = s.ChrBank }
        | Camerica s ->
            { zero with
                Kind = KindCamerica
                CamericaPrgBank = s.PrgBank }
        | Bf9096 s ->
            { zero with
                Kind = KindBf9096
                Bf9096Block = s.Block
                Bf9096Page = s.Page }
        | Mmc1 s -> withMmc1 KindMmc1 s zero
        | Mmc1a s -> withMmc1 KindMmc1a s zero
        | Mmc3 s ->
            { zero with
                Kind = KindMmc3
                Mmc3BankSelect = s.BankSelect
                Mmc3Banks = Array.copy s.Banks
                Mmc3MirrorInt = mirrorToInt s.Mirror
                Mmc3PrgRamProtect = s.PrgRamProtect }
        | TxSRom s ->
            { zero with
                Kind = KindTxSRom
                Mmc3BankSelect = s.BankSelect
                Mmc3Banks = Array.copy s.Banks
                Mmc3MirrorInt = mirrorToInt s.Mirror
                Mmc3PrgRamProtect = s.PrgRamProtect }
        | Mmc2(s, latch) ->
            { zero with
                Kind = KindMmc2
                Mmc2PrgBank = s.PrgBank
                Mmc2MirrorInt = mirrorToInt s.Mirror
                ChrLatch = chrLatchToDto (latch.FullSnapshot()) }
        | Mmc4(s, latch) ->
            { zero with
                Kind = KindMmc4
                Mmc4PrgBank = s.PrgBank
                Mmc4MirrorInt = mirrorToInt s.Mirror
                ChrLatch = chrLatchToDto (latch.FullSnapshot()) }
        | Vrc(s, v, irq) ->
            { zero with
                Kind = KindVrc
                VrcMapper = v.Mapper
                VrcPrgLow = s.PrgLow
                VrcPrgHigh = s.PrgHigh
                VrcChr = Array.copy s.Chr
                VrcMirrorInt = mirrorToInt s.Mirror
                VrcPrgSwap = s.PrgSwap
                VrcWramEnable = s.WramBit
                VrcIrq = irq.FullSnapshot() }
        | Vrc6(s, v, irq, audio) ->
            { zero with
                Kind = KindVrc6
                Vrc6Mapper = v.Mapper
                Vrc6Prg16 = s.Prg16
                Vrc6Prg8 = s.Prg8
                Vrc6Chr = Array.copy s.Chr
                Vrc6MirrorInt = vrc6BankingToInt s
                Vrc6PrgRamEnable = Vrc6.prgRamEnabled s
                VrcIrq = irq.FullSnapshot()
                Vrc6Audio = audio.FullSnapshot() }
        | Vrc1 s ->
            { zero with
                Kind = KindVrc1
                Vrc1Prg8000 = s.Prg8000
                Vrc1PrgA000 = s.PrgA000
                Vrc1PrgC000 = s.PrgC000
                Vrc1Chr0 = s.Chr0
                Vrc1Chr1 = s.Chr1
                Vrc1MirrorInt = mirrorToInt s.Mirror }
        | Vrc3(s, irq) ->
            { zero with
                Kind = KindVrc3
                Vrc3Prg16 = s.Prg16
                Vrc3Irq = irq.FullSnapshot() }
        | Bandai(s, irq, eeprom) ->
            { zero with
                Kind = KindBandai
                BandaiPrg16 = s.Prg16
                BandaiChr = Array.copy s.Chr
                BandaiMirrorInt = mirrorToInt s.Mirror
                BandaiIrq = irq.FullSnapshot()
                BandaiEeprom = eeprom.FullSnapshot()
                BandaiVariant =
                    match s.Variant with
                    | BandaiFcg.Lz93d50 -> 0
                    | BandaiFcg.Fcg12 -> 1
                    | BandaiFcg.Lz93d50Sram -> 2
                    | BandaiFcg.Lz93d50C01 -> 3
                BandaiPrgRam = s.PrgRam }
        | Namcot76 s ->
            { zero with
                Kind = KindNamcot76
                Namcot76BankSelect = s.BankSelect
                Namcot76Banks = Array.copy s.Banks }
        | Namcot108 s ->
            { zero with
                Kind = KindNamcot108
                Namcot108BankSelect = s.BankSelect
                Namcot108Banks = Array.copy s.Banks }
        | Namcot3425 s ->
            { zero with
                Kind = KindNamcot3425
                Namcot108BankSelect = s.BankSelect
                Namcot108Banks = Array.copy s.Banks }
        | Namco118 s ->
            { zero with
                Kind = KindNamco118
                Namcot108BankSelect = s.BankSelect
                Namcot108Banks = Array.copy s.Banks }
        | Namcot3453(s, screenB) ->
            { zero with
                Kind = KindNamcot3453
                Namcot108BankSelect = s.BankSelect
                Namcot108Banks = Array.copy s.Banks
                Bandai74161ScreenB = screenB }
        | Namco163(s, irq, audio) ->
            { zero with
                Kind = KindNamco163
                Namco163Chr = Array.copy s.Chr
                Namco163Nt = Array.copy s.Nt
                Namco163Prg = Array.copy s.Prg
                Namco163Irq = irq.FullSnapshot()
                Namco163Audio = audio.FullSnapshot() }
        | Mmc5(s, rt, irq) ->
            { zero with
                Kind = KindMmc5
                Mmc5PrgMode = s.PrgMode
                Mmc5ChrMode = s.ChrMode
                Mmc5ExRamMode = s.ExRamMode
                Mmc5PrgRamBank = s.PrgRamBank
                Mmc5PrgBanks = Array.copy s.PrgBanks
                Mmc5ChrBanks = Array.copy s.ChrBanks
                Mmc5ChrUpper = s.ChrUpper
                Mmc5NtMapping = s.NtMapping
                Mmc5FillTile = s.FillTile
                Mmc5FillAttr = s.FillAttr
                Mmc5RamProtect1 = s.RamProtect1
                Mmc5RamProtect2 = s.RamProtect2
                Mmc5ExRam = rt.SnapshotExRam()
                Mmc5MultA = rt.MultA
                Mmc5MultB = rt.MultB
                Mmc5Irq = irq.FullSnapshot() }
        | Vrc7(s, _, irq, audio) ->
            { zero with
                Kind = KindVrc7
                Vrc7Prg0 = s.Prg0
                Vrc7Prg1 = s.Prg1
                Vrc7Prg2 = s.Prg2
                Vrc7Chr = Array.copy s.Chr
                Vrc7MirrorInt = mirrorToInt s.Mirror
                Vrc7PrgRamEnable = s.PrgRamEnable
                VrcIrq = irq.FullSnapshot()
                Vrc7Audio = audio.FullSnapshot() }
        | Jaleco(s, irq) ->
            { zero with
                Kind = KindJaleco
                JalecoPrg = Array.copy s.Prg
                JalecoChr = Array.copy s.Chr
                JalecoMirrorInt = mirrorToInt s.Mirror
                JalecoIrq = irq.FullSnapshot() }
        | Sunsoft(s, irq, audio) ->
            { zero with
                Kind = KindSunsoft
                SunsoftCommand = s.Command
                SunsoftChr = Array.copy s.Chr
                SunsoftPrg = Array.copy s.Prg
                SunsoftWorkRam = s.WorkRam
                SunsoftMirror = s.Mirror
                SunsoftIrq = irq.FullSnapshot()
                SunsoftAudio = audio.FullSnapshot() }
        | Irem(s, irq) ->
            { zero with
                Kind = KindIrem
                IremPrg = Array.copy s.Prg
                IremChr = Array.copy s.Chr
                IremMirrorInt = s.Mirror
                IremIrq = irq.FullSnapshot() }
        | IremG101 s ->
            { zero with
                Kind = KindIremG101
                IremPrg = Array.copy s.Prg
                IremChr = Array.copy s.Chr
                IremG101Mode = s.Mode
                IremMirrorInt = mirrorToInt s.Mirror }
        | TaitoX1005 s ->
            { zero with
                Kind = KindTaitoX1005
                TaitoPrg = Array.copy s.Prg
                TaitoChr2K = Array.copy s.Chr2K
                TaitoChr1K = Array.copy s.Chr1K
                TaitoMirrorInt = mirrorToInt s.Mirror
                TaitoRamPermission = s.RamPermission }
        | Sunsoft4 s ->
            { zero with
                Kind = KindSunsoft4
                Sunsoft4Chr = Array.copy s.Chr
                Sunsoft4Nt = Array.copy s.Nt
                Sunsoft4PrgBank = s.PrgBank
                Sunsoft4Mirror = s.Mirror
                Sunsoft4UseChrNt = s.UseChrNt
                Sunsoft4PrgRam = s.PrgRam }
        | Sunsoft3(s, irq) ->
            { zero with
                Kind = KindSunsoft3
                Sunsoft3Chr = Array.copy s.Chr
                Sunsoft3PrgBank = s.PrgBank
                Sunsoft3Mirror = s.Mirror
                Sunsoft3Irq = irq.FullSnapshot() }
        | TaitoTc0190 s ->
            { zero with
                Kind = KindTaitoTc0190
                TaitoPrg = Array.copy s.Prg
                TaitoChr2K = Array.copy s.Chr2K
                TaitoChr1K = Array.copy s.Chr1K
                TaitoMirrorInt = mirrorToInt s.Mirror }
        | TaitoTc0690 s ->
            { zero with
                Kind = KindTaitoTc0690
                TaitoPrg = Array.copy s.Prg
                TaitoChr2K = Array.copy s.Chr2K
                TaitoChr1K = Array.copy s.Chr1K
                TaitoMirrorInt = mirrorToInt s.Mirror }
        | JalecoJf13 s ->
            { zero with
                Kind = KindJalecoJf13
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.ChrBank }
        | JalecoJfxx s ->
            { zero with
                Kind = KindJalecoJfxx
                CnromChrBank = s.ChrBank }
        | Sunsoft1 s ->
            { zero with
                Kind = KindSunsoft1
                GxromPrgBank = s.ChrLo
                GxromChrBank = s.ChrHi }
        | IremTamS1 s ->
            { zero with
                Kind = KindIremTamS1
                UxromPrgBank = s.PrgBank
                IremMirrorInt = mirrorToInt s.Mirror }
        | CnromProtect s ->
            { zero with
                Kind = KindCnromProtect
                CnromChrBank = s.ChrBank
                CnromProtectChrEnabled = s.ChrEnabled
                CnromProtectLockedReads = s.LockedReads }
        | Bandai74161 s ->
            { zero with
                Kind = KindBandai74161
                GxromPrgBank = s.PrgBank
                GxromChrBank = s.ChrBank
                Bandai74161ScreenB = s.ScreenB
                Bandai74161Variant =
                    match s.Variant with
                    | Mapper70.Hardwired -> 0
                    | Mapper70.MirrorControl -> 1 }
        | TaitoX1017 s ->
            { zero with
                Kind = KindTaitoX1017
                TaitoChr2K = Array.sub s.Chr 0 2
                TaitoChr1K = Array.sub s.Chr 2 4
                TaitoPrg = Array.copy s.Prg
                TaitoMirrorInt = mirrorToInt s.Mirror
                TaitoX1017ChrMode = s.ChrMode
                TaitoX1017RamPerm = Array.copy s.RamPerm }

    let mapperFromDto (d: MapperDto) : MapperState =
        match d.Kind with
        | k when k = KindUxrom -> Uxrom { PrgBank = d.UxromPrgBank &&& 0xFF }
        | k when k = KindUn1rom -> Un1rom { PrgBank = d.UxromPrgBank &&& 0x07 }
        | k when k = KindBnrom ->
            Bnrom
                { Mapper34.initial with
                    PrgBank = d.UxromPrgBank &&& 0xFF }
        | k when k = KindJalecoJf11 ->
            JalecoJf11
                { PrgBank = d.GxromPrgBank &&& 0x03
                  ChrBank = d.GxromChrBank &&& 0x0F }
        | k when k = KindUxrom180 -> Uxrom180 { PrgBank = d.UxromPrgBank &&& 0x07 }
        | k when k = KindJalecoJf17 ->
            JalecoJf17
                { PrgBank = d.UxromPrgBank &&& 0xFF
                  ChrBank = d.JalecoJf17Chr &&& 0x0F
                  PrgFlag = d.JalecoJf17PrgFlag
                  ChrFlag = d.JalecoJf17ChrFlag }
        | k when k = KindJalecoJf19 ->
            JalecoJf19
                { PrgBank = d.UxromPrgBank &&& 0x0F
                  ChrBank = d.JalecoJf17Chr &&& 0x0F
                  PrgFlag = d.JalecoJf17PrgFlag
                  ChrFlag = d.JalecoJf17ChrFlag }
        | k when k = KindJalecoJf16 ->
            JalecoJf16
                { PrgBank = d.UxromPrgBank &&& 0x07
                  ChrBank = d.JalecoJf16Chr &&& 0x0F
                  Mirror = intToMirror d.IremMirrorInt }
        | k when k = KindSunsoft89 ->
            Sunsoft89
                { PrgBank = d.UxromPrgBank &&& 0x07
                  ChrBank = d.CnromChrBank &&& 0x0F
                  ScreenB = d.Bandai74161ScreenB }
        | k when k = KindOekaKids ->
            let u = Mapper96Unit()

            u.Restore
                { PrgBank = d.GxromPrgBank &&& 0x03
                  OuterChr = d.GxromChrBank &&& 0x04
                  InnerChr = d.UxromPrgBank &&& 0x03
                  LastAddr = d.CnromChrBank &&& 0x3FFF }

            OekaKids u
        | k when k = KindSunsoft2 ->
            Sunsoft2
                { PrgBank = d.UxromPrgBank &&& 0xFF
                  ChrEnabled = d.Sunsoft2ChrEnabled }
        | k when k = KindNina001 ->
            Nina001
                { PrgBank = d.Nina001Prg &&& 0xFF
                  ChrBank0 = d.Nina001Chr0 &&& 0x0F
                  ChrBank1 = d.Nina001Chr1 &&& 0x0F }
        | k when k = KindAction52 ->
            Action52
                { Chip = d.Mmc2PrgBank &&& 0xFF
                  Page = d.UxromPrgBank &&& 0x1F
                  SameBank = d.Action52SameBank
                  ChrBank = d.CnromChrBank &&& 0x3F
                  Mirror = intToMirror d.IremMirrorInt }
        | k when k = KindAction53 ->
            Action53
                { Select = d.GxromPrgBank &&& 0x81
                  ChrBank = d.CnromChrBank &&& 0x03
                  Inner = d.UxromPrgBank &&& 0x0F
                  Mode = d.GxromChrBank &&& 0x3F
                  Outer = d.Mmc2PrgBank &&& 0xFF }
        | k when k = KindNsf ->
            Nsf
                { Banks = takeBytes 8 d.Mmc3Banks
                  Chips = MapperNsf.chipsFor (byte d.UxromPrgBank) }
        | k when k = KindInlNsf -> InlNsf { Banks = takeBytes 8 d.Mmc3Banks }
        | k when k = KindAxrom -> Axrom { Bank = d.AxromBank &&& 0xFF }
        | k when k = KindCnrom -> Cnrom { ChrBank = d.CnromChrBank &&& 0xFF }
        | k when k = KindCprom -> Cprom { ChrBank = d.CnromChrBank &&& 0x03 }
        | k when k = KindGxrom ->
            Gxrom
                { PrgBank = d.GxromPrgBank &&& 0xFF
                  ChrBank = d.GxromChrBank &&& 0x03 }
        | k when k = KindIremLrog017 ->
            IremLrog017
                { PrgBank = d.GxromPrgBank &&& 0x0F
                  ChrBank = d.GxromChrBank &&& 0x0F }
        | k when k = KindNamco210 ->
            Namco210
                { Variant =
                    (if d.Bandai74161Variant = 1 then
                         Mapper210.Namco340
                     else
                         Mapper210.Namco175)
                  Chr = takeBytes 8 d.Namco163Chr
                  Prg = takeBytes 3 d.Namco163Prg
                  Mirror = intToMirror d.Mmc3MirrorInt
                  RamEnabled = d.VrcWramEnable }
        | k when k = KindColordreams ->
            Colordreams
                { PrgBank = d.ColordreamsPrgBank &&& 0x03
                  ChrBank = d.ColordreamsChrBank &&& 0x0F }
        | k when k = KindCamerica -> Camerica { PrgBank = d.CamericaPrgBank &&& 0x0F }
        | k when k = KindBf9096 ->
            Bf9096
                { Block = d.Bf9096Block &&& 0xFF
                  Page = d.Bf9096Page &&& 0x03 }
        | k when k = KindMmc1 -> Mmc1(mmc1StateFromDto d)
        | k when k = KindMmc1a -> Mmc1a(mmc1StateFromDto d)
        | k when k = KindMmc3 ->
            Mmc3
                { BankSelect = d.Mmc3BankSelect
                  Banks = takeBytes 8 d.Mmc3Banks
                  Mirror = intToMirror d.Mmc3MirrorInt
                  PrgRamProtect = d.Mmc3PrgRamProtect }
        | k when k = KindTxSRom ->
            TxSRom
                { BankSelect = d.Mmc3BankSelect
                  Banks = takeBytes 8 d.Mmc3Banks
                  Mirror = intToMirror d.Mmc3MirrorInt
                  PrgRamProtect = d.Mmc3PrgRamProtect }
        | k when k = KindMmc2 ->
            let latch = Mmc2LatchUnit()
            latch.Restore(chrLatchFromDto d.ChrLatch)

            Mmc2(
                { PrgBank = d.Mmc2PrgBank &&& 0x0F
                  Mirror = intToMirror d.Mmc2MirrorInt },
                latch
            )
        | k when k = KindMmc4 ->
            let latch = Mmc2LatchUnit()
            latch.Restore(chrLatchFromDto d.ChrLatch)

            Mmc4(
                { PrgBank = d.Mmc4PrgBank &&& 0x0F
                  Mirror = intToMirror d.Mmc4MirrorInt },
                latch
            )
        | k when k = KindVrc ->
            let irq = VrcIrq()
            irq.Restore d.VrcIrq

            Vrc(
                { PrgLow = d.VrcPrgLow &&& 0xFF
                  PrgHigh = d.VrcPrgHigh &&& 0xFF
                  Chr = takeIntsMasked 8 0x1FF d.VrcChr
                  Mirror = intToMirror d.VrcMirrorInt
                  PrgSwap = d.VrcPrgSwap
                  WramBit = d.VrcWramEnable },
                Vrc.variantFor d.VrcMapper,
                irq
            )
        | k when k = KindVrc6 ->
            let irq = VrcIrq()
            irq.Restore d.VrcIrq
            let audio = Vrc6Audio()
            audio.Restore d.Vrc6Audio

            Vrc6(
                { Prg16 = d.Vrc6Prg16 &&& 0x0F
                  Prg8 = d.Vrc6Prg8 &&& 0x1F
                  Chr = takeIntsMasked 8 0xFF d.Vrc6Chr
                  Banking = intToVrc6Banking d.Vrc6MirrorInt d.Vrc6PrgRamEnable },
                Vrc6.variantFor6 d.Vrc6Mapper,
                irq,
                audio
            )
        | k when k = KindVrc1 ->
            Vrc1
                { Prg8000 = d.Vrc1Prg8000 &&& 0x0F
                  PrgA000 = d.Vrc1PrgA000 &&& 0x0F
                  PrgC000 = d.Vrc1PrgC000 &&& 0x0F
                  Chr0 = d.Vrc1Chr0 &&& 0x1F
                  Chr1 = d.Vrc1Chr1 &&& 0x1F
                  Mirror = intToMirror d.Vrc1MirrorInt }
        | k when k = KindVrc3 ->
            let irq = Vrc3Irq()
            irq.Restore d.Vrc3Irq
            Vrc3({ Prg16 = d.Vrc3Prg16 &&& 0x07 }, irq)
        | k when k = KindBandai ->
            let variant =
                match d.BandaiVariant with
                | 1 -> BandaiFcg.Fcg12
                | 2 -> BandaiFcg.Lz93d50Sram
                | 3 -> BandaiFcg.Lz93d50C01
                | _ -> BandaiFcg.Lz93d50

            let irq = BandaiFcgIrq(directCounter = (variant = BandaiFcg.Fcg12))
            irq.Restore d.BandaiIrq
            let is24C01 = (variant = BandaiFcg.Lz93d50C01)
            let eeprom = SerialEeprom(if is24C01 then X24C01 else C24C02)
            eeprom.Restore d.BandaiEeprom

            Bandai(
                { Prg16 = d.BandaiPrg16 &&& 0xFF
                  Chr = takeIntsMasked 8 0xFF d.BandaiChr
                  Mirror = intToMirror d.BandaiMirrorInt
                  Variant = variant
                  PrgRam = d.BandaiPrgRam },
                irq,
                eeprom
            )
        | k when k = KindNamcot76 ->
            Namcot76
                { BankSelect = d.Namcot76BankSelect
                  Banks = takeBytes 8 d.Namcot76Banks }
        | k when k = KindNamcot108 ->
            Namcot108
                { BankSelect = d.Namcot108BankSelect
                  Banks = takeBytes 8 d.Namcot108Banks }
        | k when k = KindNamcot3425 ->
            Namcot3425
                { BankSelect = d.Namcot108BankSelect
                  Banks = takeBytes 8 d.Namcot108Banks }
        | k when k = KindNamco118 ->
            Namco118
                { BankSelect = d.Namcot108BankSelect
                  Banks = takeBytes 8 d.Namcot108Banks }
        | k when k = KindNamcot3453 ->
            Namcot3453(
                { BankSelect = d.Namcot108BankSelect
                  Banks = takeBytes 8 d.Namcot108Banks },
                d.Bandai74161ScreenB
            )
        | k when k = KindNamco163 ->
            let irq = Namco163Irq()
            irq.Restore d.Namco163Irq
            let audio = Namco163Audio()
            audio.Restore d.Namco163Audio

            Namco163(
                { Chr = takeBytes 8 d.Namco163Chr
                  Nt = takeBytes 4 d.Namco163Nt
                  Prg = takeBytes 3 d.Namco163Prg },
                irq,
                audio
            )
        | k when k = KindMmc5 ->
            let rt = Mmc5Runtime()
            rt.LoadExRam d.Mmc5ExRam
            rt.RestoreMult(d.Mmc5MultA, d.Mmc5MultB)
            let irq = Mmc5Irq()
            irq.Restore d.Mmc5Irq
            Mmc5(mmc5StateFromDto d, rt, irq)
        | k when k = KindVrc7 ->
            let irq = VrcIrq()
            irq.Restore d.VrcIrq
            let audio = Vrc7Audio()
            audio.Restore d.Vrc7Audio

            Vrc7(
                { Prg0 = d.Vrc7Prg0 &&& 0xFF
                  Prg1 = d.Vrc7Prg1 &&& 0xFF
                  Prg2 = d.Vrc7Prg2 &&& 0xFF
                  Chr = takeIntsMasked 8 0xFF d.Vrc7Chr
                  Mirror = intToMirror d.Vrc7MirrorInt
                  PrgRamEnable = d.Vrc7PrgRamEnable },
                Vrc7.variantFor7 85,
                irq,
                audio
            )
        | k when k = KindJaleco ->
            let irq = JalecoSs88006Irq()
            irq.Restore d.JalecoIrq

            Jaleco(
                { Prg = takeIntsMasked 3 0xFF d.JalecoPrg
                  Chr = takeIntsMasked 8 0xFF d.JalecoChr
                  Mirror = intToMirror d.JalecoMirrorInt },
                irq
            )
        | k when k = KindSunsoft ->
            let irq = Fme7Irq()
            irq.Restore d.SunsoftIrq
            let audio = Fme75BAudio()
            audio.Restore d.SunsoftAudio

            Sunsoft(
                { Command = d.SunsoftCommand &&& 0x0F
                  Chr = takeBytes 8 d.SunsoftChr
                  Prg = takeBytes 3 d.SunsoftPrg
                  WorkRam = d.SunsoftWorkRam
                  Mirror = d.SunsoftMirror },
                irq,
                audio
            )
        | k when k = KindIrem ->
            let irq = IremH3001Irq()
            irq.Restore d.IremIrq

            Irem(
                { Prg = takeBytesOr Mapper65.initial.Prg d.IremPrg
                  Chr = takeBytes 8 d.IremChr
                  Mirror = d.IremMirrorInt },
                irq
            )
        | k when k = KindTaitoX1005 ->
            TaitoX1005
                { Prg = takeBytes 3 d.TaitoPrg
                  Chr2K = takeBytes 2 d.TaitoChr2K
                  Chr1K = takeBytes 4 d.TaitoChr1K
                  Mirror = intToMirror d.TaitoMirrorInt
                  RamPermission = d.TaitoRamPermission }
        | k when k = KindSunsoft4 ->
            Sunsoft4
                { Chr = takeBytes 4 d.Sunsoft4Chr
                  Nt = takeBytes 2 d.Sunsoft4Nt
                  PrgBank = d.Sunsoft4PrgBank
                  Mirror = d.Sunsoft4Mirror
                  UseChrNt = d.Sunsoft4UseChrNt
                  PrgRam = d.Sunsoft4PrgRam }
        | k when k = KindSunsoft3 ->
            let irq = Sunsoft3Irq()
            irq.Restore d.Sunsoft3Irq

            Sunsoft3(
                { Chr = takeBytes 4 d.Sunsoft3Chr
                  PrgBank = d.Sunsoft3PrgBank
                  Mirror = d.Sunsoft3Mirror },
                irq
            )
        | k when k = KindTaitoTc0190 ->
            TaitoTc0190
                { Prg = takeBytes 2 d.TaitoPrg
                  Chr2K = takeBytes 2 d.TaitoChr2K
                  Chr1K = takeBytes 4 d.TaitoChr1K
                  Mirror = intToMirror d.TaitoMirrorInt }
        | k when k = KindTaitoTc0690 ->
            TaitoTc0690
                { Prg = takeBytes 2 d.TaitoPrg
                  Chr2K = takeBytes 2 d.TaitoChr2K
                  Chr1K = takeBytes 4 d.TaitoChr1K
                  Mirror = intToMirror d.TaitoMirrorInt }
        | k when k = KindIremG101 ->
            IremG101
                { Prg = takeBytes 2 d.IremPrg
                  Chr = takeBytes 8 d.IremChr
                  Mode = d.IremG101Mode
                  Mirror = intToMirror d.IremMirrorInt }
        | k when k = KindJalecoJf13 ->
            JalecoJf13
                { PrgBank = d.GxromPrgBank &&& 0xFF
                  ChrBank = d.GxromChrBank &&& 0x07 }
        | k when k = KindJalecoJfxx -> JalecoJfxx { ChrBank = d.CnromChrBank &&& 0x03 }
        | k when k = KindSunsoft1 ->
            Sunsoft1
                { ChrLo = d.GxromPrgBank &&& 0x07
                  ChrHi = d.GxromChrBank &&& 0x07 }
        | k when k = KindIremTamS1 ->
            IremTamS1
                { PrgBank = d.UxromPrgBank
                  Mirror = intToMirror d.IremMirrorInt }
        | k when k = KindCnromProtect ->
            CnromProtect
                { ChrBank = d.CnromChrBank &&& 0xFF
                  ChrEnabled = d.CnromProtectChrEnabled
                  LockedReads = d.CnromProtectLockedReads }
        | k when k = KindTaitoX1017 ->
            TaitoX1017
                { Chr = Array.append (takeBytes 2 d.TaitoChr2K) (takeBytes 4 d.TaitoChr1K)
                  ChrMode = d.TaitoX1017ChrMode
                  Mirror = intToMirror d.TaitoMirrorInt
                  RamPerm = takeBytes 3 d.TaitoX1017RamPerm
                  Prg = takeBytes 3 d.TaitoPrg }
        | k when k = KindBandai74161 ->
            Bandai74161
                { PrgBank = d.GxromPrgBank &&& 0xFF
                  ChrBank = d.GxromChrBank &&& 0x0F
                  ScreenB = d.Bandai74161ScreenB
                  Variant =
                    if d.Bandai74161Variant = 1 then
                        Mapper70.MirrorControl
                    else
                        Mapper70.Hardwired }
        | _ -> Nrom


    let private into (prev: byte[] option) (src: byte[]) : byte[] =
        match prev with
        | Some d when d.Length = src.Length && not (obj.ReferenceEquals(d, src)) ->
            Array.blit src 0 d 0 src.Length
            d
        | _ -> Array.copy src

    let private formatVersionFor (mapper: MapperDto) (mmc5ChrBg: int[]) (mmc5Audio: int[]) (wave: int[]) : int =
        if wave.Length > 0 then
            Sunsoft5BWaveFormatVersion
        elif mmc5Audio.Length > 0 then
            Mmc5AudioFormatVersion
        elif Array.exists (fun v -> v <> 0) mmc5ChrBg then
            Mmc5ChrBgFormatVersion
        elif mapper.Vrc6MirrorInt > 3 then
            Vrc6BankingFormatVersion
        else
            FormatVersion

    let private versionError (version: int) : Result<'a, string> =
        Error(sprintf "セーブフォーマット版が不一致: %d（期待 %d から %d）" version FormatVersion Sunsoft5BWaveFormatVersion)

    let toDtoReusing (prev: SaveState option) (machine: NesMachine) : SaveState =
        let cart = NesMachine.cartridge machine
        let ppu = NesMachine.ppu machine
        let pb = NesMachine.ppuBus machine
        let apu = NesMachine.apu machine

        let mapper = mapperToDto (NesMachine.mapper machine)
        let mmc5ChrBg = mmc5ChrBgOf (NesMachine.mapper machine)
        let mmc5Audio = mmc5AudioOf (NesMachine.mapper machine)
        let wave = sunsoft5BWaveOf (NesMachine.mapper machine)

        { FormatVersion = formatVersionFor mapper mmc5ChrBg mmc5Audio wave
          RomHash = romHash cart
          RomName = ""
          Cpu =
            let c = NesMachine.cpu machine

            { A = c.A
              X = c.X
              Y = c.Y
              SP = c.SP
              PC = c.PC
              P = c.P
              Cycles = uint64 c.Cycles
              NmiPending = c.NmiPending
              IrqPending = c.IrqPending
              IrqDelay = c.IrqDelay
              IrqBypassMask = c.IrqBypassMask }
          Ram = into (prev |> Option.map (fun d -> d.Ram)) (NesMachine.ram machine)
          PrgRam = into (prev |> Option.map (fun d -> d.PrgRam)) cart.PrgRam
          Ppu =
            { Ctrl = ppu.Ctrl
              Mask = ppu.Mask
              Status = ppu.Status
              OamAddr = ppu.OamAddr
              Oam = into (prev |> Option.map (fun d -> d.Ppu.Oam)) ppu.Oam
              V = ppu.V
              T = ppu.T
              X = ppu.X
              W = ppu.W
              ScrollX = ppu.ScrollX
              ScrollY = ppu.ScrollY
              FrameScrollX = ppu.FrameScrollX
              FrameScrollY = ppu.FrameScrollY
              FrameScrollNt = ppu.FrameScrollNt
              ReadBuf = ppu.ReadBuf
              Scanline = ppu.Scanline
              Cycle = ppu.Cycle
              FrameCount = ppu.FrameCount
              BgLine = into (prev |> Option.map (fun d -> d.Ppu.BgLine)) ppu.BgLine
              DataReadStamp = ppu.DataReadStamp
              OpenBus = ppu.OpenBus }
          Vram =
            match prev with
            | Some d -> pb.SnapshotVramInto d.Vram
            | None -> pb.SnapshotVram()
          Palette = pb.SnapshotPalette()
          ChrRam =
            match prev with
            | Some d -> pb.SnapshotChrInto d.ChrRam
            | None -> pb.SnapshotChr()
          ChrBanks = pb.SnapshotChrBanks()
          MirrorInt = mirrorToInt pb.Mirror
          SuppressA12 = pb.SuppressA12
          Mapper = mapper
          Mmc3Irq = (NesMachine.mmc3Irq machine).FullSnapshot()
          Controllers = Array.copy (NesMachine.controllers machine)
          Apu =
            { FrameCounter =
                let fc = apu.FrameCounter

                { Mode5Step = fc.Mode5Step
                  IrqInhibit = fc.IrqInhibit
                  Cycle = fc.Cycle
                  ResetDelay = fc.ResetDelay }
              Pulse1 =
                let p = apu.Pulse1

                { Duty = p.Duty
                  LengthHalt = p.LengthHalt
                  ConstantVolume = p.ConstantVolume
                  Volume = p.Volume
                  SweepEnabled = p.SweepEnabled
                  SweepPeriod = p.SweepPeriod
                  SweepNegate = p.SweepNegate
                  SweepShift = p.SweepShift
                  SweepReload = p.SweepReload
                  SweepDivider = p.SweepDivider
                  TimerPeriod = p.TimerPeriod
                  TimerValue = p.TimerValue
                  DutyStep = p.DutyStep
                  LengthCounter = p.LengthCounter
                  EnvelopeStart = p.EnvelopeStart
                  EnvelopeDivider = p.EnvelopeDivider
                  EnvelopeDecay = p.EnvelopeDecay
                  Enabled = p.Enabled
                  IsPulse1 = p.IsPulse1 }
              Pulse2 =
                let p = apu.Pulse2

                { Duty = p.Duty
                  LengthHalt = p.LengthHalt
                  ConstantVolume = p.ConstantVolume
                  Volume = p.Volume
                  SweepEnabled = p.SweepEnabled
                  SweepPeriod = p.SweepPeriod
                  SweepNegate = p.SweepNegate
                  SweepShift = p.SweepShift
                  SweepReload = p.SweepReload
                  SweepDivider = p.SweepDivider
                  TimerPeriod = p.TimerPeriod
                  TimerValue = p.TimerValue
                  DutyStep = p.DutyStep
                  LengthCounter = p.LengthCounter
                  EnvelopeStart = p.EnvelopeStart
                  EnvelopeDivider = p.EnvelopeDivider
                  EnvelopeDecay = p.EnvelopeDecay
                  Enabled = p.Enabled
                  IsPulse1 = p.IsPulse1 }
              Triangle =
                let t = apu.Triangle

                { LengthHalt = t.LengthHalt
                  LinearReloadValue = t.LinearReloadValue
                  LinearReload = t.LinearReload
                  LinearCounter = t.LinearCounter
                  TimerPeriod = t.TimerPeriod
                  TimerValue = t.TimerValue
                  SequenceStep = t.SequenceStep
                  LengthCounter = t.LengthCounter
                  Enabled = t.Enabled }
              Noise =
                let n = apu.Noise

                { LengthHalt = n.LengthHalt
                  ConstantVolume = n.ConstantVolume
                  Volume = n.Volume
                  Mode1 = n.Mode1
                  TimerPeriod = n.TimerPeriod
                  TimerValue = n.TimerValue
                  Shift = NoiseChannel.shift n
                  LengthCounter = n.LengthCounter
                  EnvelopeStart = n.EnvelopeStart
                  EnvelopeDivider = n.EnvelopeDivider
                  EnvelopeDecay = n.EnvelopeDecay
                  Enabled = n.Enabled }
              Dmc =
                let d = apu.Dmc

                { IrqEnabled = d.IrqEnabled
                  Loop = d.Loop
                  RatePeriod = d.RatePeriod
                  RateValue = d.RateValue
                  OutputLevel = d.OutputLevel
                  SampleAddress = d.SampleAddress
                  BytesRemaining = d.BytesRemaining
                  StartAddress = d.StartAddress
                  StartLength = d.StartLength
                  SampleBuffer = d.SampleBuffer
                  ShiftReg = d.ShiftReg
                  BitsRemaining = d.BitsRemaining
                  Silence = d.Silence
                  Irq = d.Irq
                  Enabled = d.Enabled
                  DmaDelay = d.DmaDelay }
              EvenCycle = apu.EvenCycle
              FrameIrq = apu.FrameIrq
              SampleAcc = int64 apu.SampleAcc }
          Sync =
            let sy = NesMachine.sync machine

            { WantNmi = sy.WantNmi
              LastNmi = sy.LastNmi
              WantIrq = machine.Bus.Irq.Pending
              LastIrq = sy.LastIrq
              BusAccessCount = sy.BusAccessCount }
          Settled = into (prev |> Option.map (fun d -> d.Settled)) machine.Settled
          HasSettled = machine.HasSettled
          NmiDepth = machine.Bus.Sync.NmiDepth
          OpenBusAge = ppu.OpenBusAge
          DataBus = machine.Bus.DataBus
          BgHeld = into (prev |> Option.map (fun d -> d.BgHeld)) ppu.BgHeld
          SprHeld = into (prev |> Option.map (fun d -> d.SprHeld)) ppu.SprHeld
          BgFetchV = ppu.BgFetchV
          FrameIrqClear = apu.FrameIrqClear
          DmcStopPlan = apu.Dmc.StopPlan
          DmcLateDma = apu.Dmc.LateDma
          Mmc5ChrBg = mmc5ChrBg
          Mmc5Audio = mmc5Audio
          Sunsoft5BWave = wave }

    let toDto (machine: NesMachine) : SaveState = toDtoReusing None machine

    let private unreadable (s: SaveState) : string option =
        if isNull (box s.Ram) then
            Some "Ram"
        elif isNull (box s.PrgRam) then
            Some "PrgRam"
        elif isNull (box s.Vram) then
            Some "Vram"
        elif isNull (box s.Palette) then
            Some "Palette"
        elif isNull (box s.ChrRam) then
            Some "ChrRam"
        elif isNull (box s.Mmc3Irq) then
            Some "Mmc3Irq"
        elif isNull (box s.Controllers) then
            Some "Controllers"
        elif s.Controllers |> Array.exists (fun c -> isNull (box c)) then
            Some "Controllers[]"
        else
            None

    let private withKind (kind: int) (variant: int) (d: MapperDto) : MapperDto =
        if d.Kind = kind && d.BandaiVariant = variant then
            d
        else
            { d with
                Kind = kind
                BandaiVariant = variant }

    let private mapperFor (live: MapperState) (d: MapperDto) : MapperState =
        match live with
        | Mmc2(_, latch) ->
            Mmc2(
                { PrgBank = d.Mmc2PrgBank &&& 0x0F
                  Mirror = intToMirror d.Mmc2MirrorInt },
                latch
            )
        | Mmc4(_, latch) ->
            Mmc4(
                { PrgBank = d.Mmc4PrgBank &&& 0x0F
                  Mirror = intToMirror d.Mmc4MirrorInt },
                latch
            )
        | Mmc5(_, rt, irq) ->
            if isNull (box d.Mmc5ExRam) || isNull (box d.Mmc5Irq) then
                failwith "Mapper.Mmc5ExRam か Mapper.Mmc5Irq が欠けています"

            Mmc5(mmc5StateFromDto d, rt, irq)
        | OekaKids _ -> mapperFromDto (withKind KindOekaKids d.BandaiVariant d)
        | Vrc(_, variant, _) ->
            match mapperFromDto (withKind KindVrc d.BandaiVariant d) with
            | Vrc(next, _, _) when variant.IsVrc2 -> Vrc(Vrc.withVrc2Limits next, variant, VrcIrq())
            | Vrc(next, _, irq) -> Vrc(next, variant, irq)
            | other -> other
        | _ ->
            let fresh = mapperToDto live
            mapperFromDto (withKind fresh.Kind fresh.BandaiVariant d)

    let private adoptMapper (live: MapperState) (restored: MapperState) (d: MapperDto) : MapperState =
        match live, restored with
        | OekaKids u, OekaKids next ->
            u.Restore next.State
            live
        | _, Mmc5(_, rt, irq) ->
            rt.LoadExRam d.Mmc5ExRam
            rt.RestoreMult(d.Mmc5MultA, d.Mmc5MultB)
            irq.Restore d.Mmc5Irq
            restored
        | _ -> restored

    let private latchFor (live: MapperState) (d: MapperDto) : Mmc2Latch.State voption =
        match live with
        | Mmc2 _
        | Mmc4 _ -> ValueSome(chrLatchFromDto d.ChrLatch)
        | _ -> ValueNone

    let private chrOffsetsOf (mapper: MapperState) (latch: Mmc2Latch.State voption) (cart: Cartridge) : int[] =
        match latch with
        | ValueSome state ->
            let buf = Array.zeroCreate<int> 8
            Mmc2Latch.chrBankOffsetsInto buf state cart.ChrRom.Length
            buf
        | ValueNone -> Mapper.chrBankOffsets mapper cart

    let private ntSourcesOf (mapper: MapperState) (cart: Cartridge) : int[] option =
        match mapper with
        | Namco163(ns, _, _) -> Some(Namco163.ntSources ns cart)
        | Namcot3425 ns -> Some(Mapper95.ntSources ns)
        | TxSRom ns -> Some(Mapper118.ntSources ns)
        | Sunsoft4 ns -> Some(Mapper68.ntSources ns cart)
        | Mmc5(ms, _, _) -> Some(Mapper5.ntSources ms)
        | IremLrog017 _ -> Some(Mapper77.ntSources cart)
        | Vrc6(vs, _, _, _) when Vrc6.usesNtSources vs -> Some(Vrc6.ntSources vs cart)
        | TaitoX1005 ts when cart.Header.Mapper = 207 -> Some(Mapper80.alternateNtSources ts)
        | _ -> None

    [<NoComparison; NoEquality>]
    type private Prepared =
        { Cpu: CpuState
          Ppu: PpuState
          Apu: ApuState
          Sync: CpuPpuSync
          Mapper: MapperState
          Latch: Mmc2Latch.State voption
          Mirror: NametableMirror
          ChrOffsets: int[]
          NtSources: int[] option }

    let private prepare (machine: NesMachine) (s: SaveState) : Prepared =
        let cart = NesMachine.cartridge machine

        let freshPpu = NesMachine.ppu machine

        let newPpu =
            { freshPpu with
                Ctrl = s.Ppu.Ctrl
                Mask = s.Ppu.Mask
                Status = s.Ppu.Status
                OamAddr = s.Ppu.OamAddr
                Oam = takeBytes freshPpu.Oam.Length s.Ppu.Oam
                V = s.Ppu.V
                T = s.Ppu.T
                X = s.Ppu.X &&& 0x07uy
                W = s.Ppu.W
                ScrollX = s.Ppu.ScrollX
                ScrollY = s.Ppu.ScrollY
                FrameScrollX = s.Ppu.FrameScrollX
                FrameScrollY = s.Ppu.FrameScrollY
                FrameScrollNt = s.Ppu.FrameScrollNt
                ReadBuf = s.Ppu.ReadBuf
                Scanline = s.Ppu.Scanline
                Cycle = s.Ppu.Cycle
                FrameCount = s.Ppu.FrameCount
                BgLine = takeBytes freshPpu.BgLine.Length s.Ppu.BgLine
                DataReadStamp = s.Ppu.DataReadStamp
                OpenBus = s.Ppu.OpenBus
                OpenBusAge = s.OpenBusAge
                BgHeld = takeBytesOrEmpty freshPpu.BgHeld.Length s.BgHeld
                SprHeld = takeBytesOrEmpty freshPpu.SprHeld.Length s.SprHeld
                BgFetchV = s.BgFetchV }

        let freshApu = NesMachine.apu machine

        let pulseFromDto (p: PulseDto) : PulseChannel.State =
            { Duty = p.Duty &&& 0x3
              LengthHalt = p.LengthHalt
              ConstantVolume = p.ConstantVolume
              Volume = p.Volume &&& 0xF
              SweepEnabled = p.SweepEnabled
              SweepPeriod = p.SweepPeriod
              SweepNegate = p.SweepNegate
              SweepShift = p.SweepShift &&& 0x7
              SweepReload = p.SweepReload
              SweepDivider = p.SweepDivider
              TimerPeriod = p.TimerPeriod &&& 0x7FF
              TimerValue = p.TimerValue &&& 0x7FF
              DutyStep = p.DutyStep &&& 7
              LengthCounter = p.LengthCounter
              EnvelopeStart = p.EnvelopeStart
              EnvelopeDivider = p.EnvelopeDivider
              EnvelopeDecay = p.EnvelopeDecay &&& 0xF
              Enabled = p.Enabled
              IsPulse1 = p.IsPulse1 }

        let fc = s.Apu.FrameCounter
        let t = s.Apu.Triangle
        let n = s.Apu.Noise
        let dmc = s.Apu.Dmc

        let newApu =
            { freshApu with
                FrameCounter =
                    { Mode5Step = fc.Mode5Step
                      IrqInhibit = fc.IrqInhibit
                      Cycle = fc.Cycle
                      ResetDelay = fc.ResetDelay }
                Pulse1 = pulseFromDto s.Apu.Pulse1
                Pulse2 = pulseFromDto s.Apu.Pulse2
                Triangle =
                    { LengthHalt = t.LengthHalt
                      LinearReloadValue = t.LinearReloadValue
                      LinearReload = t.LinearReload
                      LinearCounter = t.LinearCounter
                      TimerPeriod = t.TimerPeriod &&& 0x7FF
                      TimerValue = t.TimerValue &&& 0x7FF
                      SequenceStep = t.SequenceStep &&& 31
                      LengthCounter = t.LengthCounter
                      Enabled = t.Enabled }
                Noise =
                    { LengthHalt = n.LengthHalt
                      ConstantVolume = n.ConstantVolume
                      Volume = n.Volume &&& 0xF
                      Mode1 = n.Mode1
                      TimerPeriod = n.TimerPeriod &&& 0xFFF
                      TimerValue = n.TimerValue &&& 0xFFF
                      Shift = n.Shift
                      Pending = 0
                      LengthCounter = n.LengthCounter
                      EnvelopeStart = n.EnvelopeStart
                      EnvelopeDivider = n.EnvelopeDivider
                      EnvelopeDecay = n.EnvelopeDecay &&& 0xF
                      Enabled = n.Enabled }
                Dmc =
                    { IrqEnabled = dmc.IrqEnabled
                      Loop = dmc.Loop
                      RatePeriod = dmc.RatePeriod &&& 0x1FF
                      RateValue = dmc.RateValue &&& 0x1FF
                      OutputLevel = dmc.OutputLevel &&& 0x7F
                      SampleAddress = 0x8000 ||| (dmc.SampleAddress &&& 0x7FFF)
                      BytesRemaining = dmc.BytesRemaining
                      StartAddress = 0x8000 ||| (dmc.StartAddress &&& 0x7FFF)
                      StartLength = dmc.StartLength
                      SampleBuffer = dmc.SampleBuffer
                      ShiftReg = dmc.ShiftReg
                      BitsRemaining = dmc.BitsRemaining
                      Silence = dmc.Silence || dmc.BitsRemaining = 0
                      Irq = dmc.Irq
                      Enabled = dmc.Enabled
                      DmaDelay = dmc.DmaDelay
                      StopPlan = s.DmcStopPlan
                      LateDma = s.DmcLateDma }
                EvenCycle = s.Apu.EvenCycle
                FrameIrq = s.Apu.FrameIrq
                FrameIrqClear = s.FrameIrqClear
                SampleAcc = int (max 0L (min (int64 Apu.ApuClockHz - 1L) s.Apu.SampleAcc))
                SumMix = 0
                SumPulse1 = 0
                SumPulse2 = 0
                SumTriangle = 0
                SumNoise = 0
                SumDmc = 0
                SumCycles = 0 }

        let live = NesMachine.mapper machine
        let newMapper = mapperFor live s.Mapper |> withMmc5ChrBg s.Mmc5ChrBg
        let latch = latchFor live s.Mapper

        let droppedVrcIrq =
            match newMapper with
            | Vrc(_, variant, irq) when variant.IsVrc2 -> s.Mapper.VrcIrq <> irq.FullSnapshot()
            | _ -> false

        let cpu: CpuState =
            { A = s.Cpu.A
              X = s.Cpu.X
              Y = s.Cpu.Y
              SP = s.Cpu.SP
              PC = s.Cpu.PC
              P = s.Cpu.P
              Cycles = float s.Cpu.Cycles
              NmiPending = s.Cpu.NmiPending
              IrqPending = s.Cpu.IrqPending && (not droppedVrcIrq || Apu.irqAsserted newApu)
              IrqDelay = s.Cpu.IrqDelay
              IrqBypassMask = s.Cpu.IrqBypassMask }

        let sync: CpuPpuSync =
            { WantNmi = s.Sync.WantNmi
              LastNmi = s.Sync.LastNmi
              LastIrq = s.Sync.LastIrq
              LastApuIrq = false
              LastMapperIrq = false
              FreshNmi = false
              FreshIrq = false
              NmiDepth = 0
              BusAccessCount = s.Sync.BusAccessCount
              InOamDma = false }

        { Cpu = cpu
          Ppu = newPpu
          Apu = newApu
          Sync = sync
          Mapper = newMapper
          Latch = latch
          Mirror =
            (match newMapper with
             | Vrc(_, variant, _) when variant.IsVrc2 -> Vrc.vrc2Mirror (intToMirror s.MirrorInt)
             | _ -> intToMirror s.MirrorInt)
          ChrOffsets = chrOffsetsOf newMapper latch cart
          NtSources = ntSourcesOf newMapper cart }

    let private commit (machine: NesMachine) (s: SaveState) (next: Prepared) : NesMachine =
        let cart = NesMachine.cartridge machine
        let ram = NesMachine.ram machine
        Array.blit s.Ram 0 ram 0 (min s.Ram.Length ram.Length)
        Array.blit s.PrgRam 0 cart.PrgRam 0 (min s.PrgRam.Length cart.PrgRam.Length)

        let ctrls = NesMachine.controllers machine

        for i in 0 .. (min ctrls.Length s.Controllers.Length) - 1 do
            ctrls.[i] <- s.Controllers.[i]

        let pb = NesMachine.ppuBus machine
        pb.LoadVram s.Vram
        pb.LoadPalette s.Palette
        pb.LoadChr s.ChrRam
        pb.SetMirror next.Mirror
        pb.SuppressA12 <- s.SuppressA12
        (NesMachine.mmc3Irq machine).Restore s.Mmc3Irq

        match next.Latch, NesMachine.chrLatch machine with
        | ValueSome state, Some unit -> unit.Restore state
        | _ -> ()

        let mapper = adoptMapper (NesMachine.mapper machine) next.Mapper s.Mapper
        Array.blit next.ChrOffsets 0 pb.ChrBanksBuffer 0 next.ChrOffsets.Length
        pb.ChrProtected <- Mapper.chrProtected mapper

        match next.NtSources with
        | Some sources -> pb.SetNtSources sources
        | None -> pb.ClearNtSources()

        match mapper with
        | Mmc5(ms, rt, _) ->
            pb.SetFill(ms.FillTile, ms.FillAttr * 0x55uy)
            pb.SetExGraphics(ms.ExRamMode = 1, rt.ExRamBuffer)
            Mapper5.connectBgChr pb (PpuState.tallSprites next.Ppu.Ctrl) ms cart
            rt.Audio.Restore s.Mmc5Audio
        | Sunsoft(_, _, audio) -> audio.RestoreWave s.Sunsoft5BWave
        | _ -> ()

        PpuState.forgetWork next.Ppu

        let restored =
            NesMachine.withDynamic next.Cpu next.Ppu mapper next.Apu next.Sync machine

        let settled = s.Settled

        if not (isNull (box settled)) && settled.Length = restored.Settled.Length then
            Array.blit settled 0 restored.Settled 0 settled.Length
            restored.HasSettled <- s.HasSettled
            restored.Bus.Sync.NmiDepth <- s.NmiDepth

        restored.Bus.DataBus <- s.DataBus
        restored

    let applyDto (machine: NesMachine) (s: SaveState) : Result<NesMachine, string> =
        if not (isReadableVersion s.FormatVersion) then
            versionError s.FormatVersion
        else
            let cart = NesMachine.cartridge machine

            let sameRom =
                romHash cart = s.RomHash
#if FABLE_COMPILER
                || (s.RomHash.StartsWith "fnv-" && legacyHashRom cart = s.RomHash)
#endif

            if not sameRom then
                Error "セーブの ROM が現在ロード中の ROM と一致しません（別 ROM のセーブは適用できません）"
            else
                match unreadable s with
                | Some name -> Error(sprintf "セーブデータに欠けた項目があります: %s" name)
                | None ->
                    let prepared =
                        try
                            Ok(prepare machine s)
                        with ex ->
                            Error(sprintf "セーブデータの適用に失敗: %s" ex.Message)

                    match prepared with
                    | Ok next -> Ok(commit machine s next)
                    | Error e -> Error e


    [<Literal>]
    let MaxBytes = 4 * 1024 * 1024

    let private nul (v: objnull) = isNull v

    let missing (s: SaveState) : string option =
        [ "RomHash", (fun () -> nul (box s.RomHash))
          "RomName", (fun () -> nul (box s.RomName))
          "Cpu", (fun () -> nul (box s.Cpu))
          "Ram", (fun () -> nul (box s.Ram))
          "PrgRam", (fun () -> nul (box s.PrgRam))
          "Ppu", (fun () -> nul (box s.Ppu))
          "Ppu.Oam", (fun () -> nul (box s.Ppu.Oam))
          "Ppu.BgLine", (fun () -> nul (box s.Ppu.BgLine))
          "Vram", (fun () -> nul (box s.Vram))
          "Palette", (fun () -> nul (box s.Palette))
          "ChrRam", (fun () -> nul (box s.ChrRam))
          "ChrBanks", (fun () -> nul (box s.ChrBanks))
          "Mapper", (fun () -> nul (box s.Mapper))
          "Mapper.Mmc3Banks", (fun () -> nul (box s.Mapper.Mmc3Banks))
          "Mapper.ChrLatch", (fun () -> nul (box s.Mapper.ChrLatch))
          "Mapper.VrcChr", (fun () -> nul (box s.Mapper.VrcChr))
          "Mapper.Vrc6Chr", (fun () -> nul (box s.Mapper.Vrc6Chr))
          "Mapper.VrcIrq", (fun () -> nul (box s.Mapper.VrcIrq))
          "Mapper.Vrc6Audio", (fun () -> nul (box s.Mapper.Vrc6Audio))
          "Mapper.Vrc3Irq", (fun () -> nul (box s.Mapper.Vrc3Irq))
          "Mapper.BandaiChr", (fun () -> nul (box s.Mapper.BandaiChr))
          "Mapper.BandaiIrq", (fun () -> nul (box s.Mapper.BandaiIrq))
          "Mapper.BandaiEeprom", (fun () -> nul (box s.Mapper.BandaiEeprom))
          "Mapper.BandaiEeprom.Memory", (fun () -> nul (box s.Mapper.BandaiEeprom.Memory))
          "Mapper.BandaiEeprom.PendingAddresses", (fun () -> nul (box s.Mapper.BandaiEeprom.PendingAddresses))
          "Mapper.BandaiEeprom.PendingValues", (fun () -> nul (box s.Mapper.BandaiEeprom.PendingValues))
          "Mapper.Namcot76Banks", (fun () -> nul (box s.Mapper.Namcot76Banks))
          "Mapper.Namcot108Banks", (fun () -> nul (box s.Mapper.Namcot108Banks))
          "Mapper.Namco163Chr", (fun () -> nul (box s.Mapper.Namco163Chr))
          "Mapper.Namco163Nt", (fun () -> nul (box s.Mapper.Namco163Nt))
          "Mapper.Namco163Prg", (fun () -> nul (box s.Mapper.Namco163Prg))
          "Mapper.Namco163Irq", (fun () -> nul (box s.Mapper.Namco163Irq))
          "Mapper.Namco163Audio", (fun () -> nul (box s.Mapper.Namco163Audio))
          "Mapper.Namco163Audio.SoundRam", (fun () -> nul (box s.Mapper.Namco163Audio.SoundRam))
          "Mapper.Namco163Audio.ChannelOut", (fun () -> nul (box s.Mapper.Namco163Audio.ChannelOut))
          "Mapper.Mmc5PrgBanks", (fun () -> nul (box s.Mapper.Mmc5PrgBanks))
          "Mapper.Mmc5ChrBanks", (fun () -> nul (box s.Mapper.Mmc5ChrBanks))
          "Mapper.Mmc5ExRam", (fun () -> nul (box s.Mapper.Mmc5ExRam))
          "Mapper.Mmc5Irq", (fun () -> nul (box s.Mapper.Mmc5Irq))
          "Mapper.Vrc7Chr", (fun () -> nul (box s.Mapper.Vrc7Chr))
          "Mapper.Vrc7Audio", (fun () -> nul (box s.Mapper.Vrc7Audio))
          "Mapper.Vrc7Audio.Custom", (fun () -> nul (box s.Mapper.Vrc7Audio.Custom))
          "Mapper.Vrc7Audio.ChFnum", (fun () -> nul (box s.Mapper.Vrc7Audio.ChFnum))
          "Mapper.Vrc7Audio.ChBlock", (fun () -> nul (box s.Mapper.Vrc7Audio.ChBlock))
          "Mapper.Vrc7Audio.ChInst", (fun () -> nul (box s.Mapper.Vrc7Audio.ChInst))
          "Mapper.Vrc7Audio.ChVol", (fun () -> nul (box s.Mapper.Vrc7Audio.ChVol))
          "Mapper.Vrc7Audio.ChKeyOn", (fun () -> nul (box s.Mapper.Vrc7Audio.ChKeyOn))
          "Mapper.Vrc7Audio.ChSustain", (fun () -> nul (box s.Mapper.Vrc7Audio.ChSustain))
          "Mapper.Vrc7Audio.OpPhase", (fun () -> nul (box s.Mapper.Vrc7Audio.OpPhase))
          "Mapper.Vrc7Audio.OpEnv", (fun () -> nul (box s.Mapper.Vrc7Audio.OpEnv))
          "Mapper.Vrc7Audio.OpEgState", (fun () -> nul (box s.Mapper.Vrc7Audio.OpEgState))
          "Mapper.Vrc7Audio.ModFb0", (fun () -> nul (box s.Mapper.Vrc7Audio.ModFb0))
          "Mapper.Vrc7Audio.ModFb1", (fun () -> nul (box s.Mapper.Vrc7Audio.ModFb1))
          "Mapper.JalecoPrg", (fun () -> nul (box s.Mapper.JalecoPrg))
          "Mapper.JalecoChr", (fun () -> nul (box s.Mapper.JalecoChr))
          "Mapper.JalecoIrq", (fun () -> nul (box s.Mapper.JalecoIrq))
          "Mapper.SunsoftChr", (fun () -> nul (box s.Mapper.SunsoftChr))
          "Mapper.SunsoftPrg", (fun () -> nul (box s.Mapper.SunsoftPrg))
          "Mapper.SunsoftIrq", (fun () -> nul (box s.Mapper.SunsoftIrq))
          "Mapper.SunsoftAudio", (fun () -> nul (box s.Mapper.SunsoftAudio))
          "Mapper.SunsoftAudio.Registers", (fun () -> nul (box s.Mapper.SunsoftAudio.Registers))
          "Mapper.SunsoftAudio.Tones", (fun () -> nul (box s.Mapper.SunsoftAudio.Tones))
          "Mapper.TaitoPrg", (fun () -> nul (box s.Mapper.TaitoPrg))
          "Mapper.TaitoChr2K", (fun () -> nul (box s.Mapper.TaitoChr2K))
          "Mapper.TaitoChr1K", (fun () -> nul (box s.Mapper.TaitoChr1K))
          "Mapper.TaitoX1017RamPerm", (fun () -> nul (box s.Mapper.TaitoX1017RamPerm))
          "Mapper.IremPrg", (fun () -> nul (box s.Mapper.IremPrg))
          "Mapper.IremChr", (fun () -> nul (box s.Mapper.IremChr))
          "Mapper.IremIrq", (fun () -> nul (box s.Mapper.IremIrq))
          "Mapper.Sunsoft4Chr", (fun () -> nul (box s.Mapper.Sunsoft4Chr))
          "Mapper.Sunsoft4Nt", (fun () -> nul (box s.Mapper.Sunsoft4Nt))
          "Mapper.Sunsoft3Chr", (fun () -> nul (box s.Mapper.Sunsoft3Chr))
          "Mapper.Sunsoft3Irq", (fun () -> nul (box s.Mapper.Sunsoft3Irq))
          "Mmc3Irq", (fun () -> nul (box s.Mmc3Irq))
          "Controllers", (fun () -> nul (box s.Controllers))
          "Controllers[]", (fun () -> s.Controllers |> Array.exists (fun x -> nul (box x)))
          "Apu", (fun () -> nul (box s.Apu))
          "Apu.FrameCounter", (fun () -> nul (box s.Apu.FrameCounter))
          "Apu.Pulse1", (fun () -> nul (box s.Apu.Pulse1))
          "Apu.Pulse2", (fun () -> nul (box s.Apu.Pulse2))
          "Apu.Triangle", (fun () -> nul (box s.Apu.Triangle))
          "Apu.Noise", (fun () -> nul (box s.Apu.Noise))
          "Apu.Dmc", (fun () -> nul (box s.Apu.Dmc))
          "Sync", (fun () -> nul (box s.Sync)) ]
        |> List.tryPick (fun (name, isMissing) -> if isMissing () then Some name else None)

    let validate (s: SaveState) : Result<SaveState, string> =
        match missing s with
        | Some name -> Error(sprintf "セーブデータに欠けた項目があります: %s" name)
        | None ->
            if s.Ppu.Scanline < 0 || s.Ppu.Scanline > 261 then
                Error(sprintf "セーブデータの Ppu.Scanline が範囲外です: %d" s.Ppu.Scanline)
            elif s.Ppu.Cycle < 0 || s.Ppu.Cycle > 340 then
                Error(sprintf "セーブデータの Ppu.Cycle が範囲外です: %d" s.Ppu.Cycle)
            else
                Ok s

    let applyChecked (machine: NesMachine) (s: SaveState) : Result<NesMachine, string> =
        validate s |> Result.bind (applyDto machine)

#if !FABLE_COMPILER
    let private jsonOptions = JsonSerializerOptions(WriteIndented = false)

    let serialize (s: SaveState) : byte[] =
        JsonSerializer.SerializeToUtf8Bytes(s, jsonOptions)

    let deserialize (bytes: byte[]) : Result<SaveState, string> =
        if bytes.Length > MaxBytes then
            Error(sprintf "セーブデータが大きすぎます: %d バイト（上限 %d）" bytes.Length MaxBytes)
        else
            try
                match JsonSerializer.Deserialize<SaveState>(bytes, jsonOptions) with
                | null -> Error "セーブデータが空です"
                | s when not (isReadableVersion s.FormatVersion) -> versionError s.FormatVersion
                | s -> validate s
            with ex ->
                Error(sprintf "セーブデータの読み込みに失敗: %s" ex.Message)
#else
    let private bytesDecoder: Decoder<byte[]> =
        Decode.oneOf
            [ Decode.string |> Decode.map System.Convert.FromBase64String
              Decode.array Decode.byte ]

    let private extra =
        Extra.empty
        |> Extra.withCustom (fun (b: byte[]) -> Encode.string (System.Convert.ToBase64String b)) bytesDecoder
        |> Extra.withCustom
            (fun (v: int64) -> Encode.float (float v))
            (Decode.oneOf [ Decode.float |> Decode.map int64; Decode.int64 ])
        |> Extra.withCustom
            (fun (v: uint64) -> Encode.float (float v))
            (Decode.oneOf [ Decode.float |> Decode.map uint64; Decode.uint64 ])

    let serialize (s: SaveState) : byte[] =
        Encode.Auto.toString (s, extra = extra) |> System.Text.Encoding.UTF8.GetBytes

    let private withDefault (key: string) (fields: string) (json: string) : string =
        let t = json.TrimEnd()

        if t.Contains("\"" + key + "\"") || not (t.EndsWith "}") then
            json
        else
            t.Substring(0, t.Length - 1) + "," + fields + "}"

    let private withMissing (json: string) : string =
        json
        |> withDefault "NmiDepth" "\"Settled\":\"\",\"HasSettled\":false,\"NmiDepth\":0"
        |> withDefault "OpenBusAge" "\"OpenBusAge\":0"
        |> withDefault "DataBus" "\"DataBus\":0"
        |> withDefault "BgHeld" "\"BgHeld\":\"\",\"BgFetchV\":0"
        |> withDefault "SprHeld" "\"SprHeld\":\"\""
        |> withDefault "FrameIrqClear" "\"FrameIrqClear\":false"
        |> withDefault "DmcStopPlan" "\"DmcStopPlan\":0,\"DmcLateDma\":0"
        |> withDefault "Mmc5ChrBg" "\"Mmc5ChrBg\":[]"
        |> withDefault "Mmc5Audio" "\"Mmc5Audio\":[]"
        |> withDefault "Sunsoft5BWave" "\"Sunsoft5BWave\":[]"

    let deserialize (bytes: byte[]) : Result<SaveState, string> =
        if bytes.Length > MaxBytes then
            Error(sprintf "セーブデータが大きすぎます: %d バイト（上限 %d）" bytes.Length MaxBytes)
        else

            let json = System.Text.Encoding.UTF8.GetString bytes |> withMissing

            match Decode.Auto.fromString<SaveState> (json, extra = extra) with
            | Ok s when isReadableVersion s.FormatVersion -> validate s
            | Ok s -> versionError s.FormatVersion
            | Error e -> Error(sprintf "セーブデータの読み込みに失敗: %s" e)
#endif


#if !FABLE_COMPILER
    let slotFileName (romName: string) (slot: int) : string =
        let baseName = Path.GetFileNameWithoutExtension romName
        sprintf "%s.slot%d.savestate.json" baseName slot

    let slotThumbFileName (romName: string) (slot: int) : string =
        let baseName = Path.GetFileNameWithoutExtension romName
        sprintf "%s.slot%d.png" baseName slot

    let saveToSlot (dir: string) (romName: string) (slot: int) (machine: NesMachine) : unit =
        Directory.CreateDirectory dir |> ignore
        let dto = { toDto machine with RomName = romName }
        File.WriteAllBytes(Path.Combine(dir, slotFileName romName slot), serialize dto)

    let loadFromSlot (dir: string) (romName: string) (slot: int) (machine: NesMachine) : Result<NesMachine, string> =
        let path = Path.Combine(dir, slotFileName romName slot)

        if not (File.Exists path) then
            Error(sprintf "セーブが見つかりません: %s" path)
        elif FileInfo(path).Length > int64 MaxBytes then
            Error(sprintf "セーブデータが大きすぎます: %d バイト（上限 %d）" (FileInfo(path).Length) MaxBytes)
        else
            match deserialize (File.ReadAllBytes path) with
            | Error e -> Error e
            | Ok dto -> applyChecked machine dto
#endif
