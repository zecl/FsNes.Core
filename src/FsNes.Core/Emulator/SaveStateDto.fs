namespace FsNes.Core.Emulator

open FsNes.Core.Cpu
open FsNes.Core.Bus
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Input
open FsNes.Core.Apu

module SaveStateDto =


    type SyncDto =
        { WantNmi: bool
          LastNmi: bool
          WantIrq: bool
          LastIrq: bool
          BusAccessCount: int }

    type CpuDto =
        { A: byte
          X: byte
          Y: byte
          SP: byte
          PC: uint16
          P: byte
          Cycles: uint64
          NmiPending: bool
          IrqPending: bool
          IrqDelay: int
          IrqBypassMask: bool }

    [<Literal>]
    let FormatVersion = 24

    [<Literal>]
    let Vrc6BankingFormatVersion = 25

    [<Literal>]
    let Mmc5ChrBgFormatVersion = 26

    [<Literal>]
    let Mmc5AudioFormatVersion = 27

    [<Literal>]
    let Sunsoft5BWaveFormatVersion = 28

    let isReadableVersion (version: int) : bool =
        version >= FormatVersion && version <= Sunsoft5BWaveFormatVersion

    let mirrorToInt (m: NametableMirror) : int =
        match m with
        | Horizontal -> 0
        | Vertical -> 1
        | SingleScreenLower -> 2
        | SingleScreenUpper -> 3

    let intToMirror (i: int) : NametableMirror =
        match i with
        | 0 -> Horizontal
        | 1 -> Vertical
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper

    let vrc6BankingToInt (s: Vrc6.State) : int =
        mirrorToInt (Vrc6.mirror s) ||| (((int s.Banking &&& 0x33) ^^^ 0x20) <<< 2)

    let intToVrc6Banking (i: int) (prgRamEnable: bool) : byte =
        let mirrorBits =
            match intToMirror (i &&& 3) with
            | Vertical -> 0x00
            | Horizontal -> 0x04
            | SingleScreenLower -> 0x08
            | SingleScreenUpper -> 0x0C

        byte (
            (((i >>> 2) &&& 0x33) ^^^ 0x20)
            ||| mirrorBits
            ||| (if prgRamEnable then 0x80 else 0)
        )

    [<Literal>]
    let KindNrom = 0

    [<Literal>]
    let KindUxrom = 1

    [<Literal>]
    let KindMmc1 = 2

    [<Literal>]
    let KindMmc3 = 3

    [<Literal>]
    let KindAxrom = 4

    [<Literal>]
    let KindCnrom = 5

    [<Literal>]
    let KindGxrom = 6

    [<Literal>]
    let KindColordreams = 7

    [<Literal>]
    let KindCamerica = 8

    [<Literal>]
    let KindMmc2 = 9

    [<Literal>]
    let KindMmc4 = 10

    [<Literal>]
    let KindVrc = 11

    [<Literal>]
    let KindVrc6 = 12

    [<Literal>]
    let KindVrc1 = 13

    [<Literal>]
    let KindVrc3 = 14

    [<Literal>]
    let KindBandai = 15

    [<Literal>]
    let KindNamcot76 = 16

    [<Literal>]
    let KindNamco163 = 17

    [<Literal>]
    let KindMmc5 = 18

    [<Literal>]
    let KindVrc7 = 19

    [<Literal>]
    let KindJaleco = 20

    [<Literal>]
    let KindNamcot108 = 21

    [<Literal>]
    let KindSunsoft = 22

    [<Literal>]
    let KindTaitoX1005 = 23

    [<Literal>]
    let KindNamcot3425 = 24

    [<Literal>]
    let KindIrem = 25

    [<Literal>]
    let KindSunsoft4 = 26

    [<Literal>]
    let KindSunsoft3 = 27

    [<Literal>]
    let KindTaitoTc0190 = 28

    [<Literal>]
    let KindJalecoJf13 = 29

    [<Literal>]
    let KindIremG101 = 30

    [<Literal>]
    let KindJalecoJfxx = 31

    [<Literal>]
    let KindSunsoft1 = 32

    [<Literal>]
    let KindIremTamS1 = 33

    [<Literal>]
    let KindCnromProtect = 34

    [<Literal>]
    let KindBandai74161 = 35

    [<Literal>]
    let KindTaitoX1017 = 36

    [<Literal>]
    let KindUxrom180 = 37

    [<Literal>]
    let KindSunsoft2 = 38

    [<Literal>]
    let KindJalecoJf16 = 39

    [<Literal>]
    let KindJalecoJf17 = 40

    [<Literal>]
    let KindTxSRom = 41

    [<Literal>]
    let KindNamco118 = 42

    [<Literal>]
    let KindCprom = 43

    [<Literal>]
    let KindNina001 = 44

    [<Literal>]
    let KindBf9096 = 45

    [<Literal>]
    let KindAction52 = 46

    [<Literal>]
    let KindAction53 = 58

    [<Literal>]
    let KindTaitoTc0690 = 47

    [<Literal>]
    let KindIremLrog017 = 48

    [<Literal>]
    let KindNamco210 = 49

    [<Literal>]
    let KindNamcot3453 = 50

    [<Literal>]
    let KindUn1rom = 51

    [<Literal>]
    let KindJalecoJf11 = 52

    [<Literal>]
    let KindSunsoft89 = 53

    [<Literal>]
    let KindJalecoJf19 = 54

    [<Literal>]
    let KindOekaKids = 55

    [<Literal>]
    let KindNsf = 56

    [<Literal>]
    let KindBnrom = 57

    [<Literal>]
    let KindMmc1a = 59

    [<Literal>]
    let KindInlNsf = 60

    type Mmc2LatchDto =
        { Latch0Int: int
          Latch1Int: int
          Bank0FD: int
          Bank0FE: int
          Bank1FD: int
          Bank1FE: int }

    type MapperDto =
        { Kind: int
          UxromPrgBank: int
          AxromBank: int
          Mmc1ShiftReg: byte
          Mmc1ShiftCount: int
          Mmc1Control: byte
          Mmc1ChrBank0: byte
          Mmc1ChrBank1: byte
          Mmc1PrgBank: byte
          Mmc3BankSelect: byte
          Mmc3Banks: byte[]
          Mmc3MirrorInt: int
          Mmc3PrgRamProtect: byte
          CnromChrBank: int
          CnromProtectChrEnabled: bool
          CnromProtectLockedReads: int
          Action52SameBank: bool
          Bandai74161ScreenB: bool
          Bandai74161Variant: int
          Sunsoft2ChrEnabled: bool
          GxromPrgBank: int
          GxromChrBank: int
          Nina001Prg: int
          Nina001Chr0: int
          Nina001Chr1: int
          ColordreamsPrgBank: int
          ColordreamsChrBank: int
          CamericaPrgBank: int
          Bf9096Block: int
          Bf9096Page: int
          Mmc2PrgBank: int
          Mmc2MirrorInt: int
          Mmc4PrgBank: int
          Mmc4MirrorInt: int
          ChrLatch: Mmc2LatchDto
          VrcMapper: int
          VrcPrgLow: int
          VrcPrgHigh: int
          VrcChr: int[]
          VrcMirrorInt: int
          VrcPrgSwap: bool
          VrcWramEnable: bool
          Vrc6Mapper: int
          Vrc6Prg16: int
          Vrc6Prg8: int
          Vrc6Chr: int[]
          Vrc6MirrorInt: int
          Vrc6PrgRamEnable: bool
          VrcIrq: VrcIrqFull
          Vrc6Audio: Vrc6AudioFull
          Vrc1Prg8000: int
          Vrc1PrgA000: int
          Vrc1PrgC000: int
          Vrc1Chr0: int
          Vrc1Chr1: int
          Vrc1MirrorInt: int
          Vrc3Prg16: int
          Vrc3Irq: Vrc3IrqFull
          BandaiPrg16: int
          BandaiChr: int[]
          BandaiMirrorInt: int
          BandaiIrq: BandaiFcgIrqFull
          BandaiEeprom: SerialEepromFull
          BandaiVariant: int
          BandaiPrgRam: bool
          Namcot76BankSelect: byte
          Namcot76Banks: byte[]
          Namcot108BankSelect: byte
          Namcot108Banks: byte[]
          Namco163Chr: byte[]
          Namco163Nt: byte[]
          Namco163Prg: byte[]
          Namco163Irq: Namco163IrqFull
          Namco163Audio: Namco163AudioFull
          Mmc5PrgMode: int
          Mmc5ChrMode: int
          Mmc5ExRamMode: int
          Mmc5PrgRamBank: int
          Mmc5PrgBanks: byte[]
          Mmc5ChrBanks: int[]
          Mmc5ChrUpper: int
          Mmc5NtMapping: byte
          Mmc5FillTile: byte
          Mmc5FillAttr: byte
          Mmc5RamProtect1: byte
          Mmc5RamProtect2: byte
          Mmc5ExRam: byte[]
          Mmc5MultA: byte
          Mmc5MultB: byte
          Mmc5Irq: Mmc5IrqFull
          Vrc7Prg0: int
          Vrc7Prg1: int
          Vrc7Prg2: int
          Vrc7Chr: int[]
          Vrc7MirrorInt: int
          Vrc7PrgRamEnable: bool
          Vrc7Audio: Vrc7AudioFull
          JalecoPrg: int[]
          JalecoChr: int[]
          JalecoMirrorInt: int
          JalecoIrq: JalecoSs88006IrqFull
          SunsoftCommand: int
          SunsoftChr: byte[]
          SunsoftPrg: byte[]
          SunsoftWorkRam: byte
          SunsoftMirror: int
          SunsoftIrq: Fme7IrqFull
          SunsoftAudio: Fme75BAudioFull
          TaitoPrg: byte[]
          TaitoChr2K: byte[]
          TaitoChr1K: byte[]
          TaitoMirrorInt: int
          TaitoRamPermission: byte
          TaitoX1017ChrMode: int
          TaitoX1017RamPerm: byte[]
          IremPrg: byte[]
          IremChr: byte[]
          IremMirrorInt: int
          IremG101Mode: int
          IremIrq: IremH3001IrqFull
          Sunsoft4Chr: byte[]
          Sunsoft4Nt: byte[]
          Sunsoft4PrgBank: byte
          Sunsoft4Mirror: byte
          Sunsoft4UseChrNt: bool
          Sunsoft4PrgRam: bool
          Sunsoft3Chr: byte[]
          Sunsoft3PrgBank: byte
          Sunsoft3Mirror: byte
          Sunsoft3Irq: Sunsoft3IrqFull
          JalecoJf17Chr: int
          JalecoJf17PrgFlag: bool
          JalecoJf17ChrFlag: bool
          JalecoJf16Chr: int }

    type PpuDto =
        { Ctrl: byte
          Mask: byte
          Status: byte
          OamAddr: byte
          Oam: byte[]
          V: uint16
          T: uint16
          X: byte
          W: bool
          ScrollX: byte
          ScrollY: byte
          FrameScrollX: byte
          FrameScrollY: byte
          FrameScrollNt: byte
          ReadBuf: byte
          Scanline: int
          Cycle: int
          FrameCount: uint64
          BgLine: byte[]
          DataReadStamp: uint32
          OpenBus: byte }

    type FrameCounterDto =
        { Mode5Step: bool
          IrqInhibit: bool
          Cycle: int
          ResetDelay: int }

    type PulseDto =
        { Duty: int
          LengthHalt: bool
          ConstantVolume: bool
          Volume: int
          SweepEnabled: bool
          SweepPeriod: int
          SweepNegate: bool
          SweepShift: int
          SweepReload: bool
          SweepDivider: int
          TimerPeriod: int
          TimerValue: int
          DutyStep: int
          LengthCounter: int
          EnvelopeStart: bool
          EnvelopeDivider: int
          EnvelopeDecay: int
          Enabled: bool
          IsPulse1: bool }

    type TriangleDto =
        { LengthHalt: bool
          LinearReloadValue: int
          LinearReload: bool
          LinearCounter: int
          TimerPeriod: int
          TimerValue: int
          SequenceStep: int
          LengthCounter: int
          Enabled: bool }

    type NoiseDto =
        { LengthHalt: bool
          ConstantVolume: bool
          Volume: int
          Mode1: bool
          TimerPeriod: int
          TimerValue: int
          Shift: int
          LengthCounter: int
          EnvelopeStart: bool
          EnvelopeDivider: int
          EnvelopeDecay: int
          Enabled: bool }

    type DmcDto =
        { IrqEnabled: bool
          Loop: bool
          RatePeriod: int
          RateValue: int
          OutputLevel: int
          SampleAddress: int
          BytesRemaining: int
          StartAddress: int
          StartLength: int
          SampleBuffer: int
          ShiftReg: int
          BitsRemaining: int
          Silence: bool
          Irq: bool
          Enabled: bool
          DmaDelay: int }

    type ApuDto =
        { FrameCounter: FrameCounterDto
          Pulse1: PulseDto
          Pulse2: PulseDto
          Triangle: TriangleDto
          Noise: NoiseDto
          Dmc: DmcDto
          EvenCycle: bool
          FrameIrq: bool
          SampleAcc: int64 }

    type SaveState =
        { FormatVersion: int
          RomHash: string
          RomName: string
          Cpu: CpuDto
          Ram: byte[]
          PrgRam: byte[]
          Ppu: PpuDto
          Vram: byte[]
          Palette: byte[]
          ChrRam: byte[]
          ChrBanks: int[]
          MirrorInt: int
          SuppressA12: bool
          Mapper: MapperDto
          Mmc3Irq: Mmc3IrqFull
          Controllers: ControllerState[]
          Apu: ApuDto
          Sync: SyncDto
          Settled: byte[]
          HasSettled: bool
          NmiDepth: int
          OpenBusAge: int
          DataBus: byte
          BgHeld: byte[]
          SprHeld: byte[]
          BgFetchV: uint16
          FrameIrqClear: bool
          DmcStopPlan: int
          DmcLateDma: int
          Mmc5ChrBg: int[]
          Mmc5Audio: int[]
          Sunsoft5BWave: int[] }
