namespace FsNes.Core.Bus

open FsNes.Core.Ppu
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Input
open FsNes.Core.Apu
open FsNes.Core.Cpu

[<NoComparison; NoEquality>]
type BusState =
    { Ram: byte[]
      mutable HaltedCpu: CpuState
      mutable CartridgeLive: Cartridge
      mutable MapperLive: MapperState
      mutable PpuLive: PpuState
      mutable PpuPending: int
      mutable PpuBudget: int
      mutable PpuDeferredLive: bool
      mutable Sync: CpuPpuSync
      PpuBus: PpuBus
      Irq: Mmc3Irq
      Controllers: ControllerState[]
      mutable HyperShot: HyperShotState
      mutable OekaTablet: OekaTabletState
      mutable Zapper: ZapperState
      mutable Paddle: PaddleState
      mutable Microphone: MicrophoneState
      mutable FamilyKeyboard: FamilyKeyboardState
      mutable ApuLive: ApuState
      mutable ApuPending: int
      mutable ApuBudget: int
      mutable ApuDeferredLive: bool
      mutable ApuBatchLive: bool
      mutable ExpansionLive: bool
      mutable PrgMapMapper: MapperState
      mutable PrgMap: int[]
      mutable PrgMapBanks: byte[]
      mutable PrgMapR67: int
      mutable CycleMapper: MapperState
      mutable CycleWork: bool
      mutable Lag: int
      mutable LagLimit: int
      mutable DataBus: byte
      mutable DmaHalts: int
      mutable BusBeforeDma: byte voption
#if !FABLE_COMPILER
      mutable IdleTaint: int
      mutable CartRamAt: int
      mutable CartRamFrom: int
      mutable QuietMap: int[]
      mutable QuietRomFrom: int
#endif
      Tap: BusTap
      Cheats: CheatTable }

    member private this.KeepExpansion() =
        Apu.keepExpansion this.ApuLive (Mapper.expansionLevel this.CycleMapper this.CartridgeLive)

    member this.TickExpansion() =
        Mapper.tickExpansionAudio this.CycleMapper

        if this.ApuDeferredLive then
            let due = Apu.cyclesToExpansion this.ApuLive <= 1
            Apu.passExpansion this.ApuLive 1

            if due then
                this.KeepExpansion()

    member this.AdvanceExpansion(cycles: int) =
        if this.ApuDeferredLive && Mapper.advancesThroughSamples this.CycleMapper then
            let apu = this.ApuLive
            let from = Apu.markExpansion apu cycles

            Mapper.advanceThroughSamples
                this.CycleMapper
                this.CartridgeLive
                cycles
                apu.ExpansionLevels
                from
                apu.ExpansionCount
        elif this.ApuDeferredLive then
            let mutable left = cycles

            while left > 0 do
                let due = Apu.cyclesToExpansion this.ApuLive
                let n = min left due
                Mapper.advanceExpansionAudio this.CycleMapper n
                Apu.passExpansion this.ApuLive n

                if n = due then
                    this.KeepExpansion()

                left <- left - n
        else
            Mapper.advanceExpansionAudio this.CycleMapper cycles

    member this.FollowExpansion() =
        this.ExpansionLive <- Mapper.hasExpansionAudio this.MapperLive
        Apu.followExpansion this.ApuLive

    member this.Settle() =
        if this.Lag > 0 then
            this.PpuPending <- this.PpuPending + this.Lag
            this.ApuPending <- this.ApuPending + this.Lag

            if this.CycleWork then
                Mapper.advanceCycleIrq this.CycleMapper this.Lag

                if this.ExpansionLive then
                    this.AdvanceExpansion this.Lag

            this.Lag <- 0

        this.LagLimit <- 0

    member this.CatchUpPpu() =
        this.Settle()

        if this.PpuPending > 0 then
            CpuPpuSync.catchUp this.Sync this.PpuLive this.PpuBus this.Irq this.PpuPending
            this.PpuPending <- 0

        this.PpuBudget <- 0

    member this.RefreshPrgMap() =
        this.PrgMapMapper <- this.MapperLive
        this.PrgMap <- Mapper.prgMap this.MapperLive this.CartridgeLive
        this.PrgMapBanks <- Mapper.prgMapBanks this.MapperLive
        this.PrgMapR67 <- Mapper.prgMapR67 this.PrgMapBanks
#if !FABLE_COMPILER
        this.CartRamAt <- Mapper.plainPrgRamAt this.MapperLive this.CartridgeLive this.PpuBus.ChrRamSize
        this.CartRamFrom <- Mapper.plainPrgRamFrom this.CartRamAt
        this.QuietMap <- Mapper.quietMap this.MapperLive this.CartridgeLive this.PrgMap
        this.QuietRomFrom <- Mapper.quietRomFrom this.QuietMap
#endif

    member this.Cartridge
        with get () = this.CartridgeLive
        and set (v: Cartridge) =
            this.CartridgeLive <- v
#if !FABLE_COMPILER
            this.IdleTaint <- this.IdleTaint + 1
#endif
            this.RefreshPrgMap()

    member this.Mapper
        with get () = this.MapperLive
        and set (v: MapperState) =
            if not (LanguagePrimitives.PhysicalEquality v this.MapperLive) then
                this.LagLimit <- 0

            this.MapperLive <- v

    member this.PpuDeferred
        with get () = this.PpuDeferredLive
        and set (v: bool) =
            if not v then
                this.LagLimit <- 0

            this.PpuDeferredLive <- v

    member this.ApuDeferred
        with get () = this.ApuDeferredLive
        and set (v: bool) =
            if not v then
                this.LagLimit <- 0
            elif not this.ApuDeferredLive then
                this.Apu |> ignore
                this.FollowExpansion()

            this.ApuDeferredLive <- v
            this.ApuBatchLive <- v

    member this.ApuBatched
        with get () = this.ApuBatchLive
        and set (v: bool) = this.ApuBatchLive <- v

    member this.Ppu
        with get () =
            this.CatchUpPpu()
            this.PpuLive
        and set (v: PpuState) =
            this.CatchUpPpu()
            this.PpuLive <- v

    member this.Apu
        with get () =
            this.Settle()

            if this.ApuPending > 0 then
                Apu.advance this.ApuLive this.ApuPending |> ignore
                this.ApuPending <- 0

            this.ApuBudget <- 0
            this.ApuLive
        and set (v: ApuState) =
            this.Settle()
            this.ApuLive <- v
            this.ApuPending <- 0
            this.ApuBudget <- 0
            this.FollowExpansion()
