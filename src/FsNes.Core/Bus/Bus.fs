namespace FsNes.Core.Bus

open FsNes.Core

open FsNes.Core.Ppu
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Input
open FsNes.Core.Apu

module Bus =

    let create (cartridge: Cartridge) (mapper: MapperState) (ppu: PpuState) (ppuBus: PpuBus) : BusState =
        let irq = Mmc3Irq()
        let chrLen = cartridge.ChrRom.Length

        Mapper.chrBankOffsetsInto ppuBus.ChrBanksBuffer mapper cartridge
        ppuBus.SetMirror(Mapper.currentMirror mapper cartridge)
        ppuBus.ChrProtected <- Mapper.chrProtected mapper

        match mapper with
        | Namco163(s, _, _) -> ppuBus.SetNtSources(Namco163.ntSources s cartridge)
        | Namcot3425 s -> ppuBus.SetNtSources(Mapper95.ntSources s)
        | TxSRom s -> ppuBus.SetNtSources(Mapper118.ntSources s)
        | Sunsoft4 s -> ppuBus.SetNtSources(Mapper68.ntSources s cartridge)
        | Mmc5(s, rt, _) ->
            ppuBus.SetNtSources(Mapper5.ntSources s)
            ppuBus.SetFill(s.FillTile, s.FillAttr * 0x55uy)
            ppuBus.SetExGraphics(s.ExRamMode = 1, rt.ExRamBuffer)
            Mapper5.connectBgChr ppuBus (PpuState.tallSprites ppu.Ctrl) s cartridge
        | IremLrog017 _ -> ppuBus.SetNtSources(Mapper77.ntSources cartridge)
        | TaitoX1005 s when cartridge.Header.Mapper = 207 -> ppuBus.SetNtSources(Mapper80.alternateNtSources s)
        | _ -> ppuBus.ClearNtSources()

        match mapper with
        | Mmc3 _
        | TxSRom _
        | TaitoTc0690 _ ->
            ppuBus.OnAddress <- irq.NotifyAddress
            ppuBus.OnScheduledAddress <- irq.NotifyAddress

            match mapper with
            | TaitoTc0690 _ -> irq.TriggerDelay <- Mapper48.IrqDelayCpuCycles
            | Mmc3 _ -> irq.OnlyOnReachingZero <- Mapper4.irqOnlyOnReachingZero cartridge.Header.Submapper
            | _ -> ()
        | Mmc2(_, latch)
        | Mmc4(_, latch) ->
            ppuBus.OnChrFetched <-
                (fun addr ->
                    if latch.ApplyFetch addr then
                        latch.ChrBankOffsetsInto(ppuBus.ChrBanksBuffer, chrLen))

#if !FABLE_COMPILER
            ppuBus.LatchSelection <- latch.Selection
#endif
            ppuBus.SuppressDuringRender <- false
        | Mmc5(_, _, mmc5irq) -> ppuBus.OnScanline <- mmc5irq.ClockScanline
        | OekaKids u ->
            ppuBus.OnNametableFetch <-
                (fun addr ->
                    if u.NotifyRenderLine addr then
                        u.ChrBankOffsetsInto ppuBus.ChrBanksBuffer)
        | _ -> ()

#if !FABLE_COMPILER
        let cartRamAt = Mapper.plainPrgRamAt mapper cartridge ppuBus.ChrRamSize
        let quietMap = Mapper.quietMap mapper cartridge (Mapper.prgMap mapper cartridge)

#endif
        { Ram = Array.zeroCreate<byte> 2048
          HaltedCpu = FsNes.Core.Cpu.CpuState.create ()
          CartridgeLive = cartridge
          MapperLive = mapper
          PpuLive = ppu
          PpuPending = 0
          PpuBudget = 0
          PpuDeferredLive = not (Mapper.observesPpu mapper)
          Sync = CpuPpuSync.initial ()
          PpuBus = ppuBus
          Irq = irq
          Controllers = [| Controller.initial; Controller.initial |]
          HyperShot =
            if HeaderOverride.hasHyperShot cartridge.PrgRom cartridge.ChrRom then
                HyperShot.attached
            else
                HyperShot.initial
          OekaTablet =
            if cartridge.Header.Mapper = 96 then
                OekaTablet.attached
            else
                OekaTablet.initial
          Zapper =
            if HeaderOverride.hasZapper cartridge.PrgRom cartridge.ChrRom then
                Zapper.attached
            else
                Zapper.initial
          Paddle =
            if HeaderOverride.hasFamicomPaddle cartridge.PrgRom cartridge.ChrRom then
                Paddle.attached FamicomExpansion
            else
                Paddle.initial
          Microphone = Microphone.initial
          FamilyKeyboard =
            if HeaderOverride.hasFamilyKeyboard cartridge.PrgRom cartridge.ChrRom then
                FamilyKeyboard.attached
            else
                FamilyKeyboard.initial
          ApuLive = Apu.initial ()
          ApuPending = 0
          ApuBudget = 0
          ApuDeferredLive = true
          ApuBatchLive = true
          ExpansionLive = Mapper.hasExpansionAudio mapper
          PrgMapMapper = mapper
          PrgMap = Mapper.prgMap mapper cartridge
          PrgMapBanks = Mapper.prgMapBanks mapper
          PrgMapR67 = Mapper.prgMapR67 (Mapper.prgMapBanks mapper)
          CycleMapper = mapper
          CycleWork = Mapper.hasCycleWork mapper
          Lag = 0
          LagLimit = 0
          DataBus = 0uy
          DmaHalts = 0
          BusBeforeDma = ValueNone
#if !FABLE_COMPILER
          IdleTaint = 0
          CartRamAt = cartRamAt
          CartRamFrom = Mapper.plainPrgRamFrom cartRamAt
          QuietMap = quietMap
          QuietRomFrom = Mapper.quietRomFrom quietMap
#endif
          Tap = BusTap()
          Cheats = CheatTable() }

    let setInput (state: BusState) (player: int) (buttons: byte) : unit =
        if player >= 0 && player < state.Controllers.Length then
            state.Controllers.[player] <- Controller.setButtons state.Controllers.[player] buttons

    let irqAsserted (state: BusState) : bool = state.Irq.Pending

    let startExpansion (state: BusState) : unit =
        if not state.ExpansionLive && Mapper.hasExpansionAudio state.MapperLive then
            state.Apu |> ignore
            state.FollowExpansion()

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private cycleWork (state: BusState) : bool =
        if not (LanguagePrimitives.PhysicalEquality state.CycleMapper state.MapperLive) then
            state.Settle()
            state.CycleMapper <- state.MapperLive
            state.CycleWork <- Mapper.hasCycleWork state.MapperLive

        state.CycleWork

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let irqVisible (state: BusState) : bool =
        state.Irq.Pending
        || (cycleWork state
            && (Mapper.cycleIrqPending state.MapperLive || Mapper.mmc5IrqLine state.MapperLive))

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let beginCpuStep (state: BusState) (_pc: uint16) (nmiPending: bool) : BusState =
        if nmiPending then
            state.CatchUpPpu()

        CpuPpuSync.beginStep state.Sync nmiPending |> ignore
        state

    [<Literal>]
    let private FetchLeadPixels = 24

    let private fetchedTileCount (cycle: int) = (cycle + FetchLeadPixels) / 8

    [<Literal>]
    let private PatternLeadPixels = 19

    let private fetchedPatternCount (cycle: int) = (cycle + PatternLeadPixels) / 8

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private expansionLevelIf (state: BusState) (work: bool) : int =
        if work then
            Mapper.expansionLevel state.MapperLive state.CartridgeLive
        else
            0

    [<Literal>]
    let private LongestExpansionSpan = 29830

    let inline private apuQuiet (state: BusState) : int =
        if state.ApuDeferredLive then
            let quiet = Apu.quietCycles state.ApuLive

            if state.ExpansionLive then
                min quiet LongestExpansionSpan
            else
                quiet
        else
            min (Apu.quietCycles state.ApuLive) (Apu.cyclesToSample state.ApuLive)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tickApu (state: BusState) (work: bool) : unit =
        if state.ApuBatchLive then
            let p = state.ApuPending + 1

            if p >= state.ApuBudget then
                let before = Apu.irqAsserted state.ApuLive
                state.Sync.LastApuIrq <- before
                Apu.advanceWith state.ApuLive p (expansionLevelIf state work) |> ignore
                state.ApuPending <- 0

                state.ApuBudget <-
                    if Apu.irqAsserted state.ApuLive <> before then
                        1
                    else
                        apuQuiet state
            else
                state.ApuPending <- p
        else
            state.Sync.LastApuIrq <- Apu.irqAsserted state.ApuLive
            state.ApuLive <- Apu.tickCpuCycle state.ApuLive (expansionLevelIf state work)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tickPpu (state: BusState) : unit =
        if state.PpuDeferredLive then
            let p = state.PpuPending + 1

            if p >= state.PpuBudget then
                CpuPpuSync.catchUp state.Sync state.PpuLive state.PpuBus state.Irq p
                state.PpuPending <- 0

                state.PpuBudget <-
                    CpuPpuSync.quietCycles state.Sync state.PpuLive state.Irq (Mapper.scanlineIrqLine state.MapperLive)
            else
                state.PpuPending <- p
        else
            CpuPpuSync.tickCpuCycle state.Sync state.PpuLive state.PpuBus state.Irq

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let irqPolled (state: BusState) : bool =
        state.Sync.LastIrq || state.Sync.LastMapperIrq || state.Sync.LastApuIrq

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private keepMapperIrq (state: BusState) : unit =
        state.Sync.LastMapperIrq <- Mapper.mapperIrqPending state.MapperLive state.Irq

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private mapperIrqQuiet (state: BusState) : int =
        let quiet = Mapper.cycleIrqQuiet state.MapperLive

        if
            quiet > 0
            && state.Sync.LastMapperIrq = Mapper.mapperIrqPending state.MapperLive state.Irq
        then
            quiet
        else
            0

    let private dmcNeedsByte (state: BusState) : bool = Apu.dmcNeedsByte state.ApuLive

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private dmcHalts (state: BusState) : bool =
        Apu.dmcNeedsByte state.ApuLive || Apu.dmcAborts state.ApuLive

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tickOneCpuCycle (state: BusState) : BusState =
        state.Settle()
        let work = cycleWork state

        if work then
            keepMapperIrq state

        tickPpu state

        if work then
            Mapper.tickCycleIrq state.MapperLive
            Mapper.tickMmc3IrqDelay state.MapperLive state.Irq

            if state.ExpansionLive then
                state.TickExpansion()

            tickApu state true
        else
            tickApu state false

        state

    let private notifyOekaAddress (state: BusState) (v: uint16) : unit =
        match state.MapperLive with
        | OekaKids u when u.NotifyAddress v -> u.ChrBankOffsetsInto state.PpuBus.ChrBanksBuffer
        | _ -> ()

    let private fetchBeforeChange (state: BusState) (count: int -> int) : unit =
        let ppu = state.PpuLive

        if ppu.Scanline < PpuTiming.VisibleLines && ppu.Cycle < 256 then
            PpuBackground.catchUpFetch ppu state.PpuBus (count ppu.Cycle) |> ignore

    let private startBeforeChange (state: BusState) (count: int -> int) : unit =
        let ppu = state.PpuLive

        if state.PpuBus.WatchesChr then
            fetchBeforeChange state count
        elif ppu.Scanline < PpuTiming.VisibleLines && ppu.Cycle < 256 then
            PpuBackground.startFetch ppu state.PpuBus

    let private beforeDataAccess (state: BusState) : unit =
        if PpuState.isRendering state.Ppu then
            fetchBeforeChange state fetchedTileCount
            state.PpuBus.SuppressA12 <- true
        else
            let v = state.Ppu.V &&& 0x3FFFus

            if v < 0x3F00us then
                state.Irq.NotifyAddress v

        PpuBackdrop.beforeAddressChange state.Ppu state.PpuBus

    let private afterDataAccess (state: BusState) (before: uint16) : unit =
        let ppu = state.Ppu

        if not (PpuState.isRendering ppu) then
            let v = ppu.V &&& 0x3FFFus

            if v < 0x3F00us && v <> (before &&& 0x3FFFus) then
                state.Irq.NotifyAddress v

            notifyOekaAddress state v
        else
            state.PpuBus.SuppressA12 <- false

            if ppu.V <> before then
                PpuBackground.stepScroll ppu before

    let private readPpuRegister (state: BusState) (register: int) : byte =
        match register with
        | 2 ->
            let ppu = state.Ppu
            PpuSprites.settleOverflow ppu
            PpuSprites.settleZeroHit ppu state.PpuBus
            let result = PpuRegisters.readStatusAt ppu

            state.Ppu <- result.State
            CpuPpuSync.applyNmiUpdate state.Sync result.NmiUpdate |> ignore
            result.Data
        | 4 ->
            let data =
                if PpuSprites.drivesOamBus state.Ppu then
                    PpuSprites.oamOnBus state.Ppu
                else
                    PpuRegisters.readOamData state.Ppu

            PpuState.driveOpenBus state.Ppu data
            data
        | 7 ->
            beforeDataAccess state
            let before = state.Ppu.V
            let fetched = PpuFetch.intoReadBuffer state.Ppu state.PpuBus
            let stamp = state.Ppu.DataReadStamp
            let read, ppu' = PpuRegisters.readPpuData state.Ppu state.PpuBus
            let counted = ppu'.DataReadStamp <> stamp
            let locked = counted && Mapper.ppuDataLocked state.MapperLive

            if counted && fetched >= 0 then
                ppu'.ReadBuf <- byte fetched
                PpuFetch.disturbPattern ppu' state.PpuBus ppu'.ReadBuf

            if counted then
                state.Mapper <- Mapper.ppuDataRead state.MapperLive
                state.PpuBus.ChrProtected <- Mapper.chrProtected state.MapperLive

            let data =
                if locked then
                    PpuState.driveOpenBus ppu' 0xFFuy
                    0xFFuy
                else
                    read

            state.Ppu <- ppu'
            afterDataAccess state before
            data
        | _ -> state.Ppu.OpenBus

    let private rereadController (state: BusState) (port: int) : unit =
        let s', _ = Controller.read state.Controllers.[port]
        state.Controllers.[port] <- s'

    let private driveOutputs (state: BusState) (value: byte) : unit =
        state.Controllers.[0] <- Controller.writeStrobe state.Controllers.[0] value
        state.Controllers.[1] <- Controller.writeStrobe state.Controllers.[1] value
        state.HyperShot <- HyperShot.writeEnable value state.HyperShot
        state.OekaTablet <- OekaTablet.writeControl value state.OekaTablet
        state.Paddle <- Paddle.writeStrobe value state.Paddle
        state.FamilyKeyboard <- FamilyKeyboard.writeControl value state.FamilyKeyboard

    let private traceDma (state: BusState) (kind: BusAccess) (address: uint16) (value: byte) : unit =
        if state.Tap.TracingDma then
            state.Tap.Dma(kind, address, value)

    let private portOpenBits (state: BusState) : byte = state.DataBus &&& 0xE0uy

    let private readPort (state: BusState) (port: int) : byte =
        let s', bit = Controller.read state.Controllers.[port]
        state.Controllers.[port] <- s'

        if port = 0 then
            let struct (p', paddle) = Paddle.read4016 state.Paddle
            state.Paddle <- p'

            let mic =
                if state.Microphone.Held then
                    Microphone.read4016 (PpuRegisters.dotStamp state.Ppu) state.Microphone
                else
                    0uy

            portOpenBits state ||| ((bit ||| paddle ||| mic) &&& 0x1Fuy)
        else
            let zapper =
                Zapper.readBits
                    (Zapper.seesLight state.Ppu.FrameBuffer state.Ppu.Scanline state.Ppu.Cycle state.Zapper)
                    state.Zapper

            let p', paddle = Paddle.read4017 state.Paddle
            state.Paddle <- p'

            let low =
                (bit
                 ||| HyperShot.readBits state.HyperShot
                 ||| OekaTablet.readBits state.OekaTablet
                 ||| zapper
                 ||| paddle
                 ||| FamilyKeyboard.read4017 state.FamilyKeyboard)
                &&& 0x1Fuy

            portOpenBits state ||| low

    let private readApuStatus (state: BusState) : byte =
        let apu', status = Apu.readStatus state.Apu
        state.Apu <- apu'
        status ||| (state.DataBus &&& 0x20uy)

    let private readApuStatusByCpu (state: BusState) : byte =
        match state.BusBeforeDma with
        | ValueNone -> readApuStatus state
        | ValueSome internalBus ->
            let externalBus = state.DataBus
            state.BusBeforeDma <- ValueNone
            state.DataBus <- internalBus
            let value = readApuStatus state
            state.DataBus <- externalBus
            value

    let private readConflict (state: BusState) (haltedAddr: uint16) (register: uint16) : byte =
        match DmcDma.port register with
        | Some port ->
            let controller = state.Controllers.[port]
            let paddle = state.Paddle
            let value = readPort state port

            if haltedAddr = register then
                state.Controllers.[port] <- controller
                state.Paddle <- paddle

            state.DataBus <- value
            value
        | None ->
            if register = 0x4015us then
                readApuStatus state
            else
                state.DataBus

    let private dmcGetCycle (state: BusState) (haltedAddr: uint16) : BusState =
        let addr = Apu.dmcAddress state.Apu
        let b = Mapper.cpuReadBus state.MapperLive state.CartridgeLive addr state.DataBus
        traceDma state Read addr b
        state.DataBus <- b

        let value =
            match DmcDma.conflict haltedAddr addr with
            | Some register -> readConflict state haltedAddr register
            | None -> b

        state.Apu <- Apu.dmcProvideByte state.Apu value
        tickOneCpuCycle state

    let private repeatHaltedRead (state: BusState) (address: uint16) : unit =
        if address >= 0x2000us && address < 0x4000us then
            readPpuRegister state (int (address &&& 0x0007us)) |> ignore
        elif address = 0x4015us then
            let apu', _ = Apu.readStatus state.Apu
            state.Apu <- apu'

    let private runFullDmcDma (state: BusState) (accessAddr: uint16) : BusState =
        match DmcDma.port accessAddr with
        | Some p ->
            if DmcDma.conflict accessAddr (Apu.dmcAddress state.Apu) <> Some accessAddr then
                for _ in 1 .. DmcDma.ExtraReads do
                    rereadController state p
        | None -> repeatHaltedRead state accessAddr

#if !FABLE_COMPILER
        state.IdleTaint <- state.IdleTaint + 1
#endif
        let total = DmcDma.totalCycles state.Apu.EvenCycle
        let mutable s = state

        for i in 1 .. (total - 1) do
            traceDma s Read accessAddr 0uy
            s <- tickOneCpuCycle s

            if i < total - 1 then
                repeatHaltedRead s accessAddr

        dmcGetCycle s accessAddr

    let private runDmcDma (state: BusState) (accessAddr: uint16) : BusState =
        state.DmaHalts <- state.DmaHalts + 1

        if Apu.dmcAborts state.ApuLive then
#if !FABLE_COMPILER
            state.IdleTaint <- state.IdleTaint + 1
#endif
            repeatHaltedRead state accessAddr
            traceDma state Read accessAddr 0uy
            tickOneCpuCycle state
        else
            runFullDmcDma state accessAddr

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private refreshLagLimit (state: BusState) : unit =
        state.LagLimit <-
            if state.PpuDeferredLive && state.ApuBatchLive && not (dmcNeedsByte state) then
                let irqRoom =
                    if cycleWork state then
                        mapperIrqQuiet state
                    else
                        System.Int32.MaxValue

                max
                    0
                    (min irqRoom (min (state.PpuBudget - 1 - state.PpuPending) (state.ApuBudget - 1 - state.ApuPending)))
            else
                0

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tryLag (state: BusState) : bool =
        if state.Lag < state.LagLimit then
            state.Lag <- state.Lag + 1
            true
        else
            false

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private slowCpuCycle (state: BusState) : BusState =
        let mutable s = tickOneCpuCycle state

        if dmcHalts s then
            s <- runDmcDma s 0us

        refreshLagLimit s
        s

    let keepLinesBeforeLastCycle (state: BusState) : unit =
        let sync = state.Sync
        sync.FreshNmi <- not sync.LastNmi
        sync.FreshIrq <- not (irqPolled state)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private endCpuStepByCycle (state: BusState) (remaining: int) : BusState =
        let mutable s = state

        if remaining = 1 then
            keepLinesBeforeLastCycle state

        for _ in 1..remaining do
            if not (tryLag s) then
                s <- slowCpuCycle s

        s

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let endCpuStep (state: BusState) (cpuCycles: int) : BusState =
        let remaining = cpuCycles - state.Sync.BusAccessCount

        if remaining <= 0 then
            state
        elif remaining <= state.LagLimit - state.Lag then
            state.Lag <- state.Lag + remaining
            state.Sync.FreshNmi <- false
            state.Sync.FreshIrq <- false
            state
        else
            endCpuStepByCycle state remaining

    let consumeNmiPending (state: BusState) : bool = CpuPpuSync.consumeNmi state.Sync

    let takeNmiVector (state: BusState) : bool =
        if state.Sync.LastNmi then
            state.CatchUpPpu()
            state.Sync.WantNmi <- false
            state.Sync.LastNmi <- false
            state.Sync.NmiDepth <- state.Sync.NmiDepth + 1
            true
        else
            false

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tickAccessCycle (state: BusState) : BusState =
        state.Settle()
        let work = cycleWork state

        if work then
            keepMapperIrq state

        tickPpu state
        state.Sync.BusAccessCount <- state.Sync.BusAccessCount + 1

        if work then
            if state.ExpansionLive then
                state.TickExpansion()

            tickApu state true
            Mapper.tickCycleIrq state.MapperLive
            Mapper.tickMmc3IrqDelay state.MapperLive state.Irq
        else
            tickApu state false

        state

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private slowBeforeAccess (state: BusState) (accessAddr: uint16) : BusState =
        let s = tickAccessCycle state

        let s' =
            if dmcHalts s && not s.Sync.InOamDma then
                if accessAddr = 0x4015us then
                    s.BusBeforeDma <- ValueSome s.DataBus

                runDmcDma s accessAddr
            else
                s

        refreshLagLimit s'
        s'

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private tickBeforeAccess (state: BusState) (accessAddr: uint16) : BusState =
        if tryLag state then
            state.Sync.BusAccessCount <- state.Sync.BusAccessCount + 1
            state
        else
            slowBeforeAccess state accessAddr

    [<Literal>]
    let private Layers = 0x18uy

    let private beforeSpriteSizeChange (state: BusState) : unit =
        match state.MapperLive with
        | Mmc5 _ -> fetchBeforeChange state fetchedPatternCount
        | _ -> ()

    let private afterSpriteSizeChange (state: BusState) : unit =
        let tall = PpuState.tallSprites state.PpuLive.Ctrl
        state.Mapper <- Mapper.applyMmc5SpriteSize state.Mapper tall

        match state.MapperLive with
        | Mmc5(s, _, _) -> Mapper5.connectBgChr state.PpuBus tall s state.CartridgeLive
        | _ -> ()

    let private writePpuRegister (state: BusState) (register: int) (value: byte) : BusState =
        match register with
        | 2 ->
            PpuState.driveOpenBus state.PpuLive value
            state
        | 0 ->
            let changed = state.PpuLive.Ctrl ^^^ value

            if changed &&& PpuState.CtrlBgPattern <> 0uy then
                fetchBeforeChange state fetchedPatternCount
            elif (state.PpuLive.T >>> 10) &&& 3us <> uint16 (value &&& 0x03uy) then
                startBeforeChange state fetchedPatternCount

            if changed &&& PpuState.CtrlSpriteSize <> 0uy then
                beforeSpriteSizeChange state

            PpuSprites.resizeFetch state.PpuLive state.PpuBus value
            let result = PpuRegisters.writeCtrlAt state.PpuLive value
            state.PpuLive <- result.State

            if changed &&& PpuState.CtrlSpriteSize <> 0uy then
                afterSpriteSizeChange state

            CpuPpuSync.applyNmiUpdate state.Sync result.NmiUpdate |> ignore
            state
        | 1 ->
            if state.PpuLive.Mask <> value then
                fetchBeforeChange state fetchedTileCount
                PpuSprites.settleZeroHit state.PpuLive state.PpuBus

                match state.PpuLive.Mask &&& Layers <> 0uy, value &&& Layers <> 0uy with
                | true, false ->
                    PpuBackground.holdShift state.PpuLive state.PpuBus
                    PpuSprites.holdShift state.PpuLive state.PpuBus
                | false, true ->
                    PpuBackground.resumeShift state.PpuLive state.PpuBus
                    PpuSprites.resumeShift state.PpuLive state.PpuBus
                | _ -> ()

            PpuBackdrop.beforeMaskChange state.PpuLive state.PpuBus value
            PpuRegisters.writeMask state.PpuLive value |> ignore
            state
        | 3 ->
            PpuSprites.keepStart state.PpuLive
            PpuRegisters.writeOamAddr state.PpuLive value |> ignore
            state
        | 4 ->
            PpuSprites.keepStart state.PpuLive
            PpuRegisters.writeOamData state.PpuLive value |> ignore
            state
        | 5 ->
            if not state.PpuLive.W then
                if state.PpuLive.X <> (value &&& 0x07uy) then
                    fetchBeforeChange state fetchedTileCount
                    PpuBackground.keepFineX state.PpuLive (int (value &&& 0x07uy))
                else
                    startBeforeChange state fetchedTileCount

            PpuRegisters.writeScroll state.PpuLive value |> ignore
            state
        | 6 ->
            let wasFirst = not state.PpuLive.W

            if wasFirst then
                startBeforeChange state fetchedTileCount
            else
                fetchBeforeChange state fetchedTileCount

            let inFetch =
                not wasFirst
                && state.PpuLive.Scanline < PpuTiming.VisibleLines
                && state.PpuLive.Cycle < 256

            if not wasFirst then
                PpuBackdrop.beforeAddressChange state.PpuLive state.PpuBus

            let ppu' = PpuRegisters.writePpuAddr state.PpuLive value

            if inFetch then
                PpuBackground.retargetFetch ppu' state.PpuBus ppu'.V

            state.PpuLive <- ppu'

            if not wasFirst then
                let a = ppu'.V &&& 0x3FFFus

                if a < 0x3F00us then
                    state.Irq.NotifyAddress a

                notifyOekaAddress state ppu'.V

            state
        | 7 ->
            beforeDataAccess state
            let before = state.PpuLive.V
            state.PpuLive <- PpuRegisters.writePpuData state.PpuLive state.PpuBus value
            afterDataAccess state before
            state
        | _ -> state

    let private hasPrgRam (mapper: MapperState) (cart: Cartridge) : bool =
        Mapper.prgRamEnabled mapper && cart.PrgRam.Length > 0

    let inline private snromBlocked (state: BusState) : bool =
        match state.MapperLive with
        | Mmc1 s ->
            if Mapper1.snromA12Matters s then
                Mapper1.isSnrom state.CartridgeLive state.PpuBus.ChrRamSize
                && Mapper1.snromChrDisablesRam s (PpuTiming.addressA12 state.Ppu)
            else
                Mapper1.snromChrDisablesRam s false
                && Mapper1.isSnrom state.CartridgeLive state.PpuBus.ChrRamSize
        | _ -> false

    let private prgRamIndex (mapper: MapperState) (cart: Cartridge) (address: uint16) : int =
        let i = Mapper.prgRamBase mapper cart + int (address - 0x6000us)
        if i < cart.PrgRam.Length then i else i % cart.PrgRam.Length

    let private lowPrgOr (undriven: byte) (state: BusState) (address: uint16) : byte =
        match Mapper.lowPrgRead state.MapperLive state.CartridgeLive address with
        | ValueSome b -> b
        | ValueNone -> undriven

    let peek (state: BusState) (address: uint16) : byte =
        match address with
        | a when a < 0x2000us -> FastArray.itemUnchecked (int (a &&& 0x7FFus)) state.Ram
        | 0x4015us -> 0uy
        | 0x4016us
        | 0x4017us -> portOpenBits state
        | a when a < 0x4000us -> 0uy
        | a when a < 0x4800us -> state.DataBus
        | a when a >= 0x4800us && a < 0x5000us -> lowPrgOr 0uy state a
        | 0x5204us when
            (match state.MapperLive with
             | Mmc5 _ -> true
             | _ -> false)
            ->
            let p = state.Ppu
            let bit6 = Mapper5.mmc5StatusRead p.Scanline (p.Mask &&& 0x18uy <> 0uy)

            let bit7 =
                if Mapper.mmc5IrqPending state.MapperLive then
                    0x80uy
                else
                    0uy

            bit6 ||| bit7
        | a when a >= 0x5000us && a < 0x6000us ->
            match Mapper.mmc5Read state.MapperLive a with
            | ValueSome b -> b
            | ValueNone ->
                match Mapper.namco163IrqRead state.MapperLive a with
                | ValueSome b -> b
                | ValueNone -> lowPrgOr state.DataBus state a
        | a when a >= 0x6000us && a < 0x8000us ->
            match Mapper.taitoX1005Read state.MapperLive state.CartridgeLive a with
            | ValueSome b -> b
            | ValueNone ->
                match Mapper.sunsoftRead6000 state.MapperLive state.CartridgeLive a with
                | ValueSome b -> b
                | ValueNone ->
                    match Mapper.expansionRead state.MapperLive a with
                    | ValueSome b -> b
                    | ValueNone ->
                        if hasPrgRam state.MapperLive state.CartridgeLive then
                            state.CartridgeLive.PrgRam.[prgRamIndex state.MapperLive state.CartridgeLive a]
                        else
                            lowPrgOr (Mapper.noPrgRamRead state.MapperLive a state.DataBus) state a
        | a when a >= 0x8000us -> Mapper.cpuReadBus state.MapperLive state.CartridgeLive a state.DataBus
        | _ -> 0uy

    let poke (state: BusState) (address: uint16) (value: byte) : bool =
        match address with
        | a when a < 0x2000us ->
            state.Ram.[int (a &&& 0x7FFus)] <- value
            true
        | a when a < 0x4020us -> false
        | a when a >= 0x6000us && a < 0x8000us ->
            match Mapper.applyTaitoX1005Write state.MapperLive state.CartridgeLive a value with
            | ValueSome _ -> true
            | ValueNone ->
                if hasPrgRam state.MapperLive state.CartridgeLive then
                    state.CartridgeLive.PrgRam.[prgRamIndex state.MapperLive state.CartridgeLive a] <- value
                    true
                else
                    false
        | _ -> false

    let private writeApuReg (s: BusState) (addr: uint16) (value: byte) : BusState =
        s.Apu <- Apu.writeRegister s.Apu addr value
        s

#if !FABLE_COMPILER
    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private markIo (state: BusState) : bool =
        state.IdleTaint <- state.IdleTaint + 1
        false

#endif
    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private readPrg (state: BusState) (a: uint16) : byte =
#if !FABLE_COMPILER
        let banks = state.PrgMapBanks

#endif
        if
            not (LanguagePrimitives.PhysicalEquality state.PrgMapMapper state.MapperLive)
#if FABLE_COMPILER
            || (state.PrgMapBanks.Length = 8
                && Mapper.prgMapR67 state.PrgMapBanks <> state.PrgMapR67)
#else
            || (banks.Length = 8 && Mapper.prgMapR67 banks <> state.PrgMapR67)
#endif
        then
#if !FABLE_COMPILER
            state.IdleTaint <- state.IdleTaint + 1
#endif
            state.RefreshPrgMap()

        let map = state.PrgMap

        if map.Length = 4 then
            FastArray.itemUnchecked
                (FastArray.itemUnchecked (int (a - 0x8000us) >>> 13) map + int (a &&& 0x1FFFus))
                state.CartridgeLive.PrgRom
        else
#if !FABLE_COMPILER
            state.IdleTaint <- state.IdleTaint + 1
#endif
            Mapper.cpuReadBus state.MapperLive state.CartridgeLive a state.DataBus

#if FABLE_COMPILER
    let rec private readValueRaw (state: BusState) (address: uint16) : byte =
        let state' = tickBeforeAccess state address

#else
    let rec private readTicked (state': BusState) (address: uint16) : byte =
        if address >= 0x8000us then
            readPrg state' address
        elif address < 0x2000us then
            FastArray.itemUnchecked (int (address &&& 0x7FFus)) state'.Ram
        elif markIo state' then
            0uy
        else
#endif
        match address with
        | a when a < 0x2000us -> FastArray.itemUnchecked (int (a &&& 0x7FFus)) state'.Ram
        | a when a < 0x4000us -> readPpuRegister state' (int (a &&& 0x0007us))
        | 0x4016us -> readPort state' 0
        | 0x4017us -> readPort state' 1
        | 0x4015us -> readApuStatusByCpu state'
        | a when a < 0x4800us -> state'.DataBus
        | a when a >= 0x4800us && a < 0x5000us ->
            state'.Settle()

            match Mapper.expansionAudioRead state'.Mapper with
            | ValueSome b -> b
            | ValueNone -> lowPrgOr state'.DataBus state' a
        | 0x5204us when
            (match state'.Mapper with
             | Mmc5 _ -> true
             | _ -> false)
            ->
            let p = state'.Ppu
            let bit6 = Mapper5.mmc5StatusRead p.Scanline (p.Mask &&& 0x18uy <> 0uy)

            let bit7 = if Mapper.mmc5IrqPending state'.Mapper then 0x80uy else 0uy

            let status = bit6 ||| bit7

            match Mapper.mmc5Irq state'.Mapper with
            | Some irq -> irq.Ack()
            | None -> ()

            status
        | a when a >= 0x5000us && a < 0x6000us ->
            state'.Settle()

            match Mapper.mmc5Read state'.Mapper a with
            | ValueSome b ->
                Mapper.ackMmc5Pcm state'.Mapper a
                b
            | ValueNone ->
                match Mapper.namco163IrqRead state'.Mapper a with
                | ValueSome b -> b
                | ValueNone -> lowPrgOr state'.DataBus state' a
        | a when a >= 0x6000us && a < 0x8000us ->
            match Mapper.mmc5PrgRamRead state'.Mapper state'.Cartridge a with
            | ValueSome b -> b
            | ValueNone ->
                match Mapper.taitoX1005Read state'.Mapper state'.Cartridge a with
                | ValueSome b -> b
                | ValueNone ->
                    match Mapper.sunsoftRead6000 state'.Mapper state'.Cartridge a with
                    | ValueSome b -> b
                    | ValueNone ->
                        match Mapper.expansionRead state'.Mapper a with
                        | ValueSome b -> b
                        | ValueNone ->
                            if hasPrgRam state'.Mapper state'.Cartridge && not (snromBlocked state') then
                                state'.Cartridge.PrgRam.[prgRamIndex state'.Mapper state'.Cartridge a]
                            else
                                lowPrgOr (Mapper.noPrgRamRead state'.Mapper a state'.DataBus) state' a
        | a when a >= 0x8000us -> readPrg state' a
        | _ -> 0uy

#if !FABLE_COMPILER
    and private readValueRaw (state: BusState) (address: uint16) : byte =
        readTicked (tickBeforeAccess state address) address

#endif
    and private syncPpuMapping (state: BusState) : BusState =
        let state = catchUpBgFetch state

        Mapper.chrBankOffsetsInto state.PpuBus.ChrBanksBuffer state.MapperLive state.CartridgeLive
        state.PpuBus.SetMirror(Mapper.currentMirror state.MapperLive state.CartridgeLive)
        state.PpuBus.ChrProtected <- Mapper.chrProtected state.MapperLive

        match state.MapperLive with
        | Namco163(s, _, _) -> state.PpuBus.SetNtSources(Namco163.ntSources s state.CartridgeLive)
        | Namcot3425 s -> state.PpuBus.SetNtSources(Mapper95.ntSources s)
        | TxSRom s -> state.PpuBus.SetNtSources(Mapper118.ntSources s)
        | Sunsoft4 s -> state.PpuBus.SetNtSources(Mapper68.ntSources s state.CartridgeLive)
        | Mmc5(s, rt, _) ->
            state.PpuBus.SetNtSources(Mapper5.ntSources s)
            state.PpuBus.SetFill(s.FillTile, s.FillAttr * 0x55uy)
            state.PpuBus.SetExGraphics(s.ExRamMode = 1, rt.ExRamBuffer)
            Mapper5.connectBgChr state.PpuBus (PpuState.tallSprites state.Ppu.Ctrl) s state.CartridgeLive
        | IremLrog017 _ -> state.PpuBus.SetNtSources(Mapper77.ntSources state.CartridgeLive)
        | Vrc6(s, _, _, _) when Vrc6.usesNtSources s -> state.PpuBus.SetNtSources(Vrc6.ntSources s state.CartridgeLive)
        | TaitoX1005 s when state.CartridgeLive.Header.Mapper = 207 ->
            state.PpuBus.SetNtSources(Mapper80.alternateNtSources s)
        | _ -> state.PpuBus.ClearNtSources()

        state

    and private catchUpBgFetch (state: BusState) : BusState =
        let ppu = state.Ppu

        if ppu.Scanline < PpuTiming.VisibleLines && ppu.Cycle < 256 then
            state.Ppu <- PpuBackground.catchUpFetch ppu state.PpuBus (fetchedTileCount ppu.Cycle)
            state
        else
            state

    and private readForOamDma (state: BusState) (address: uint16) : byte =
        let value =
            if address &&& 0xFF00us = 0x4000us then
                (tickBeforeAccess state address).DataBus
            else
                readValueRaw state address

        match DmcDma.conflict state.HaltedCpu.PC address with
        | Some register ->
            state.DataBus <- value
            readConflict state state.HaltedCpu.PC register
        | None -> value

    and private copyOamBlock (state: BusState) (srcBase: uint16) (i: int) : int =
        let count = min (256 - i) ((state.LagLimit - state.Lag) / 2)

        if count > 0 then
            let from = int (srcBase &&& 0x7FFus) + i
            PpuRegisters.writeOamBlock state.PpuLive state.Ram from count
            state.DataBus <- state.Ram.[from + count - 1]
            state.Lag <- state.Lag + 2 * count
            state.Sync.BusAccessCount <- state.Sync.BusAccessCount + count
            count
        else
            0

    and private oamDma (state: BusState) (page: byte) : BusState =
        let srcBase = uint16 page <<< 8
        let mutable s = state
        let mutable dmcAt = -1
        let nmiPolled = state.Sync.LastNmi
        let irqPolled = state.Sync.LastIrq
        let apuIrqPolled = state.Sync.LastApuIrq
        let mapperIrqPolled = state.Sync.LastMapperIrq

        traceDma s Read 0x4014us 0uy
        s <- tickOneCpuCycle s

        if s.Apu.EvenCycle then
            traceDma s Read 0x4014us 0uy
            s <- tickOneCpuCycle s

        let direct =
            let p = s.Ppu

            p.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) = 0uy
            || (p.Scanline >= PpuState.VBlankScanline - 1
                && p.Scanline <= PpuState.PreRenderScanline - 7)

        PpuSprites.keepStart s.Ppu

        let plain =
            direct
            && srcBase < 0x2000us
            && not s.Tap.TracingDma
            && s.HaltedCpu.PC &&& 0xFFE0us <> 0x4000us

        let mutable i = 0

        while i < 256 do
            let copied = if plain && dmcAt < 0 then copyOamBlock s srcBase i else 0

            if copied > 0 then
                i <- i + copied
            else
                if dmcAt = i then
                    s <- dmcGetCycle s s.HaltedCpu.PC
                    traceDma s Read 0x4014us 0uy
                    s <- tickOneCpuCycle s
                    dmcAt <- -1

                let b = readForOamDma s (srcBase + uint16 i)
                s.DataBus <- b
                traceDma s Read (srcBase + uint16 i) b
                let s' = s

                if not direct then
                    PpuSprites.keepStart s'.Ppu

                PpuRegisters.writeOamData (if direct then s'.PpuLive else s'.Ppu) b |> ignore
                s <- s'

                if dmcAt < 0 && dmcNeedsByte s then
                    dmcAt <- i + 2

                traceDma s Write 0x2004us b

                if not (direct && tryLag s) then
                    s <- tickOneCpuCycle s

                    if direct then
                        refreshLagLimit s

                if dmcAt < 0 && dmcNeedsByte s then
                    dmcAt <- i + 2

                i <- i + 1

        if dmcAt = 256 then
            s <- dmcGetCycle s s.HaltedCpu.PC
        elif dmcAt = 257 then
            traceDma s Read 0x4014us 0uy
            s <- tickOneCpuCycle s
            traceDma s Read 0x4014us 0uy
            s <- dmcGetCycle (tickOneCpuCycle s) s.HaltedCpu.PC

        s.Settle()
        s.PpuBudget <- 0
        s.ApuBudget <- 0
        s.Sync.LastNmi <- nmiPolled
        s.Sync.LastIrq <- irqPolled
        s.Sync.LastApuIrq <- apuIrqPolled
        s.Sync.LastMapperIrq <- mapperIrqPolled
        s.Sync.InOamDma <- false
        s

    and private writeRaw (state: BusState) (address: uint16) (value: byte) : BusState =
        state.DataBus <- value

#if !FABLE_COMPILER
        if address >= 0x2000us || state.Ram.[int (address &&& 0x7FFus)] <> value then
            state.IdleTaint <- state.IdleTaint + 1

#endif
        if address < 0x2000us && tryLag state then
            state.Sync.BusAccessCount <- state.Sync.BusAccessCount + 1
            state.Ram.[int (address &&& 0x7FFus)] <- value
            state
        else
            if address = 0x4014us then
                state.Sync.InOamDma <- true

            let state' = tickAccessCycle state

            if
                address >= 0x2000us
                && not (
                    address >= 0x6000us
                    && address < 0x8000us
                    && Mapper.plainPrgRamBand state'.Mapper
                )
            then
                state'.CatchUpPpu()

            match address with
            | a when a < 0x2000us ->
                state'.Ram.[int (a &&& 0x7FFus)] <- value
                state'
            | a when a < 0x4000us -> writePpuRegister state' (int (a &&& 0x0007us)) value
            | 0x4014us -> oamDma state' value
            | a when a >= 0x4000us && a <= 0x4013us -> writeApuReg state' a value
            | 0x4015us -> writeApuReg state' address value
            | 0x4016us ->
                driveOutputs state' value
                state'
            | 0x4017us -> writeApuReg state' address value
            | a when a >= 0x4800us && a < 0x5000us ->
                Mapper.applyNamco163AudioDataWrite state'.Mapper value
                state'
            | a when a >= 0x5000us && a < 0x6000us ->
                match state'.Mapper with
                | Mmc5 _ ->
                    state'.Mapper <-
                        Mapper.applyMmc5RegWrite state'.Mapper (PpuState.tallSprites state'.Ppu.Ctrl) a value

                    let next = state'

                    let rendering =
                        Mapper5.isRendering next.Ppu.Scanline (next.Ppu.Mask &&& 0x18uy <> 0uy)

                    Mapper.applyMmc5IslandWrite next.Mapper a value rendering
                    startExpansion next
                    syncPpuMapping next
                | Action53 _
                | InlNsf _
                | Nsf _ ->
                    state'.Mapper <- Mapper.cpuWrite state'.Mapper state'.Cartridge a value
                    state'
                | _ ->
                    Mapper.applyNamco163IrqWrite state'.Mapper a value
                    state'
            | a when a >= 0x6000us && a < 0x8000us ->
                if Mapper.isBandaiFcg12 state'.Mapper then
                    state'.Mapper <- Mapper.cpuWrite state'.Mapper state'.Cartridge a value
                    let next = state'

                    Mapper.applyBandaiIrqWrite next.Mapper a value
                    syncPpuMapping next
                elif Mapper.mmc5PrgRamWrite state'.Mapper state'.Cartridge a value then
                    state'
                else
                    match Mapper.applyRegBand6000Write state'.Mapper a value with
                    | ValueSome m' ->
                        state'.Mapper <- m'
                        let next = state'
                        syncPpuMapping next
                    | ValueNone ->

                        match Mapper.applyTaitoX1005Write state'.Mapper state'.Cartridge a value with
                        | ValueSome m' ->
                            state'.Mapper <- m'
                            let next = state'
                            syncPpuMapping next
                        | ValueNone ->
                            match Mapper.applyNina001Write state'.Mapper a value with
                            | ValueSome m' ->
                                state'.Cartridge.PrgRam.[int (a - 0x6000us)] <- value
                                state'.Mapper <- m'
                                let next = state'
                                syncPpuMapping next
                            | ValueNone ->
                                if hasPrgRam state'.Mapper state'.Cartridge && not (snromBlocked state') then
                                    state'.Cartridge.PrgRam.[prgRamIndex state'.Mapper state'.Cartridge a] <- value
                                else
                                    state'.Mapper <- Mapper.noPrgRamWrite state'.Mapper a value

                                state'
            | a when a >= 0x8000us ->
                if (Mapper.chrLatch state'.Mapper).IsSome then
                    catchUpBgFetch state' |> ignore

                state'.Mapper <- Mapper.cpuWrite state'.Mapper state'.Cartridge a value
                let next = state'
                Mapper.applyIrqWrite next.Mapper next.Irq a value
                Mapper.applyChrWrite next.Mapper a value
                Mapper.applyVrcIrqWrite next.Mapper a value
                Mapper.applyVrc6AudioWrite next.Mapper a value
                Mapper.applyVrc7IrqWrite next.Mapper a value
                Mapper.applyVrc7AudioWrite next.Mapper a value
                Mapper.applyVrc3IrqWrite next.Mapper a value
                Mapper.applyBandaiIrqWrite next.Mapper a value
                Mapper.applyBandaiEepromWrite next.Mapper a value
                Mapper.applyJalecoIrqWrite next.Mapper a value
                Mapper.applyIremIrqWrite next.Mapper a value
                Mapper.applySunsoft3IrqWrite next.Mapper a value
                Mapper.applyFme7IrqWrite next.Mapper a value
                Mapper.applyFme75BAudioWrite next.Mapper a value
                Mapper.applyNsfAudioWrite next.Mapper a value
                Mapper.applyNamco163AudioAddr next.Mapper a value
                Mapper.applyNamco163SoundEnable next.Mapper a value
                Mapper.applyMmc5PrgWrite next.Mapper next.Cartridge a value
                syncPpuMapping next
            | _ -> state'

    let isIo (address: uint16) : bool =
        address >= 0x2000us && address < 0x6000us

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let readValue (state: BusState) (address: uint16) : byte =
        let raw =
#if FABLE_COMPILER
            readValueRaw state address
#else
            let state' = tickBeforeAccess state address

            if address >= 0x8000us then
                readPrg state' address
            elif address < 0x2000us then
                FastArray.itemUnchecked (int (address &&& 0x7FFus)) state'.Ram
            else
                readTicked state' address
#endif

        if address <> 0x4015us then
            state.DataBus <- raw

        let v =
            if state.Cheats.Active then
                state.Cheats.Apply(address, raw)
            else
                raw

        if state.Tap.Active then
#if !FABLE_COMPILER
            state.IdleTaint <- state.IdleTaint + 1
#endif
            state.Tap.CountRead address

            if state.Tap.WantsRead address then
                state.Tap.Fire(Read, address, v, v)

        v

    let haltsDuringRead (state: BusState) (address: uint16) : bool =
        let before = state.DmaHalts
        readValue state address |> ignore
        state.DmaHalts <> before

    let passCycle (state: BusState) (address: uint16) : unit =
        tickBeforeAccess state address |> ignore

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let tryPass (state: BusState) (cycles: int) : bool =
        if cycles <= state.LagLimit - state.Lag then
            state.Lag <- state.Lag + cycles
            state.Sync.BusAccessCount <- state.Sync.BusAccessCount + cycles
            true
        else
            false

    let holdIrqLine (state: BusState) : unit = state.Sync.LastApuIrq <- true

    let private tapWrite (state: BusState) (address: uint16) (value: byte) : unit =
#if !FABLE_COMPILER
        state.IdleTaint <- state.IdleTaint + 1
#endif
        state.Tap.CountWrite address

        if state.Tap.WantsWrite address then
            state.Tap.Fire(Write, address, value, peek state address)

    let write (state: BusState) (address: uint16) (value: byte) : BusState =
        if state.Tap.Active then
            tapWrite state address value

        writeRaw state address value

    let writeBeforeOamDma (state: BusState) (value: byte) : unit =
        if state.Tap.Active then
            tapWrite state 0x4014us value

        tickAccessCycle state |> ignore

    let writeBeforeStrobe (state: BusState) (value: byte) : unit =
        if state.Tap.Active then
            tapWrite state 0x4016us value

        let state = tickAccessCycle state

        if state.Apu.EvenCycle then
            driveOutputs state value

    let read (state: BusState) (address: uint16) : BusState * byte = state, readValue state address

    let markRmwDummyWrite (state: BusState) : BusState =
        match Mapper.markRmwDummyWrite state.MapperLive with
        | ValueSome m ->
#if !FABLE_COMPILER
            state.IdleTaint <- state.IdleTaint + 1
#endif
            state.Mapper <- m
            state
        | ValueNone -> state

#if !FABLE_COMPILER
    let private prgFetchIsPure (state: BusState) : bool =
        LanguagePrimitives.PhysicalEquality state.PrgMapMapper state.MapperLive
        && state.PrgMap.Length = 4
        && (state.PrgMapBanks.Length <> 8
            || Mapper.prgMapR67 state.PrgMapBanks = state.PrgMapR67)

    let private prgByte (state: BusState) (a: uint16) : byte =
        FastArray.itemUnchecked
            (FastArray.itemUnchecked (int (a - 0x8000us) >>> 13) state.PrgMap
             + int (a &&& 0x1FFFus))
            state.CartridgeLive.PrgRom

    let private nzOf (v: byte) : byte =
        (if v = 0uy then 0x02uy else 0uy) ||| (v &&& 0x80uy)

    let looksIdle (state: BusState) (op: byte) (at: uint16) (pc: uint16) : bool =
        if op = 0x4Cuy then
            pc = at
        elif
            op &&& 0x1Fuy = 0x10uy
            && pc >= 0x8000us
            && pc <= 0xFFF0us
            && prgFetchIsPure state
        then
            match prgByte state pc with
            | 0xA5uy
            | 0xC5uy -> true
            | 0xADuy
            | 0x2Cuy ->
                (prgByte state (pc + 1us) &&& 7uy) = 2uy
                && (prgByte state (pc + 2us) &&& 0xE0uy) = 0x20uy
            | _ -> false
        else
            false

    let idleLoopPeriod (state: BusState) (lastOpcode: byte) (pc: uint16) (a: byte) (p: byte) : int =
        if
            (lastOpcode <> 0x4Cuy && lastOpcode <> 0xF0uy && lastOpcode <> 0xD0uy)
            || pc < 0x8000us
            || pc > 0xFFF0us
            || not (prgFetchIsPure state)
        then
            0
        else
            let op = prgByte state pc

            if op = 0x4Cuy then
                let target =
                    uint16 (prgByte state (pc + 1us)) ||| (uint16 (prgByte state (pc + 2us)) <<< 8)

                if target = pc then 3 else 0
            elif op = 0xA5uy then
                let branchOp = prgByte state (pc + 2us)

                if (branchOp = 0xF0uy || branchOp = 0xD0uy) && prgByte state (pc + 3us) = 0xFCuy then
                    let v = FastArray.itemUnchecked (int (prgByte state (pc + 1us))) state.Ram
                    let taken = (v = 0uy) = (branchOp = 0xF0uy)

                    if taken && a = v && (p &&& 0x82uy) = nzOf v then
                        let cross = ((pc + 4us) &&& 0xFF00us) <> (pc &&& 0xFF00us)
                        if cross then 7 else 6
                    else
                        0
                else
                    0
            else
                0

    let private pollShapeTo (state: BusState) (head: uint16) (top: uint16) : int =
        if head < 0x8000us || head > 0xFFF0us then
            0
        else
            let op = prgByte state head

            if
                (op <> 0xADuy && op <> 0x2Cuy)
                || (prgByte state (head + 1us) &&& 7uy) <> 2uy
                || (prgByte state (head + 2us) &&& 0xE0uy) <> 0x20uy
            then
                0
            else
                let hasAnd = op = 0xADuy && prgByte state (head + 3us) = 0x29uy
                let at = if hasAnd then head + 5us else head + 3us
                let branch = prgByte state at
                let next = at + 2us
                let target = uint16 (int next + int (sbyte (prgByte state (at + 1us))))
                let mask = if hasAnd then prgByte state (head + 4us) else 0xFFuy

                let watched =
                    match branch with
                    | 0x10uy
                    | 0x30uy -> mask &&& 0x80uy
                    | 0x50uy
                    | 0x70uy when op = 0x2Cuy -> 0x40uy
                    | 0xF0uy
                    | 0xD0uy when hasAnd -> mask
                    | _ -> 0uy

                if target <> top || watched = 0uy || watched &&& 0x3Fuy <> 0uy then
                    0
                else
                    let cross = if (next &&& 0xFF00us) <> (top &&& 0xFF00us) then 1 else 0
                    let period = (if hasAnd then 9 else 7) + cross
                    period ||| (int watched <<< 8) ||| (int branch <<< 16)

    let statusPollShape (state: BusState) (head: uint16) : int =
        if prgFetchIsPure state then
            pollShapeTo state head head
        else
            0

    let private countedShape (state: BusState) (head: uint16) : int =
        let isPoll (at: uint16) =
            prgByte state at = 0xADuy
            && (prgByte state (at + 1us) &&& 7uy) = 2uy
            && (prgByte state (at + 2us) &&& 0xE0uy) = 0x20uy
            && prgByte state (at + 3us) = 0x29uy

        if head < 0x8000us || head > 0xFFE0us || not (isPoll head) then
            0
        else
            let mask = prgByte state (head + 4us)
            let leave = prgByte state (head + 5us)

            let twice =
                isPoll (head + 7us)
                && prgByte state (head + 11us) = mask
                && prgByte state (head + 12us) = leave

            let at = if twice then head + 14us else head + 7us
            let count = prgByte state at
            let next = at + 3us
            let target = uint16 (int next + int (sbyte (prgByte state (at + 2us))))

            if
                (leave <> 0xF0uy && leave <> 0xD0uy)
                || (count <> 0xCAuy && count <> 0x88uy && count <> 0xE8uy && count <> 0xC8uy)
                || prgByte state (at + 1us) <> 0xD0uy
                || target <> head
                || mask = 0uy
                || mask &&& 0x3Fuy <> 0uy
            then
                0
            else
                let cross = if (next &&& 0xFF00us) <> (head &&& 0xFF00us) then 1 else 0
                let period = (if twice then 21 else 13) + cross

                period
                ||| (int mask <<< 8)
                ||| (int (leave ^^^ 0x20uy) <<< 16)
                ||| (int count <<< 24)

    let private cellCountedShape (state: BusState) (head: uint16) : int =
        if
            head < 0x8000us
            || head > 0xFFE0us
            || prgByte state head <> 0xCEuy
            || prgByte state (head + 2us) >= 0x20uy
            || prgByte state (head + 3us) <> 0xD0uy
            || prgByte state (head + 4us) <> 5uy
            || prgByte state (head + 5us) <> 0xCEuy
            || prgByte state (head + 8us) <> 0xF0uy
        then
            0
        else
            let shape = pollShapeTo state (head + 10us) head

            if shape = 0 || prgByte state (head + 13us) <> 0x29uy then
                0
            else
                let cross =
                    if ((head + 10us) &&& 0xFF00us) <> ((head + 5us) &&& 0xFF00us) then
                        1
                    else
                        0

                (shape + 9 + cross) ||| (0xCE <<< 24)

    let countedPollShape (state: BusState) (head: uint16) : int =
        let shape = countedShape state head
        if shape <> 0 then shape else cellCountedShape state head

    let countedPollBack (state: BusState) (op: byte) (pc: uint16) : int =
        if pc < 0x8010us || pc > 0xFFE0us || not (prgFetchIsPure state) then
            -1
        else
            let polls (back: int) =
                let head = pc - uint16 back

                prgByte state head = 0xADuy
                && prgByte state (head + 2us) = 0x20uy
                && prgByte state (head + 3us) = 0x29uy

            let cell (back: int) =
                let head = pc - uint16 back
                prgByte state head = 0xCEuy && prgByte state (head + 5us) = 0xCEuy

            let turn (far: int) =
                if polls far then far
                elif polls (far - 7) then far - 7
                else -1

            match op with
            | 0xF0uy -> if cell 0 then 0 else turn 14
            | 0xD0uy ->
                if cell 10 then 10
                elif cell 0 || polls 0 then 0
                else turn 14
            | 0xADuy ->
                if prgByte state (pc - 1us) <> 0x20uy then -1
                elif cell 13 then 13
                else turn 10
            | 0x29uy ->
                if prgByte state (pc - 3us) <> 0x20uy then -1
                elif cell 15 then 15
                else turn 12
            | 0xCAuy
            | 0x88uy
            | 0xE8uy
            | 0xC8uy -> turn 15
            | 0xCEuy -> if cell 3 then 3 else -1
            | _ -> -1

    let countedCell (state: BusState) (head: uint16) : int =
        (int (prgByte state (head + 1us)) ||| (int (prgByte state (head + 2us)) <<< 8))
        &&& 0x7FF

    let statusPollRoom (state: BusState) (shape: int) : int =
        let ppu = state.PpuLive
        let watched = byte (shape >>> 8)
        let branch = byte (shape >>> 16)
        let line = 341
        let ahead = ppu.Cycle + 3 * state.PpuPending
        let sl = ppu.Scanline + ahead / line
        let cy = ahead % line
        let seen = ppu.Status &&& watched

        let loops =
            if branch = 0x10uy || branch = 0x50uy || branch = 0xF0uy then
                seen = 0uy
            else
                seen <> 0uy

        let dots =
            if ppu.W || not loops then
                0
            elif sl >= PpuState.VBlankScanline then
                if sl < PpuState.PreRenderScanline && ppu.Status &&& PpuState.VBlankFlag = 0uy then
                    (PpuState.PreRenderScanline - sl) * line - cy
                else
                    0
            elif
                watched &&& 0x40uy = 0uy
                || ppu.Status &&& PpuState.SpriteZeroHit <> 0uy
                || ppu.Mask &&& 0x18uy <> 0x18uy
            then
                System.Int32.MaxValue
            else
                let hit = PpuSprites.zeroHitLine ppu state.PpuBus

                if hit = System.Int32.MaxValue then
                    hit
                else
                    max 0 ((hit - sl) * line + int ppu.Oam.[PpuSprites.OamX] - cy)

        let crowded =
            if dots = 0 || sl >= PpuState.VBlankScanline then
                System.Int32.MaxValue
            else
                let last = PpuState.VBlankScanline - 1

                let until =
                    if dots = System.Int32.MaxValue then
                        last
                    else
                        min last (sl + (cy + dots) / line + 1)

                PpuSprites.overflowQuietLine ppu until

        let dots =
            if crowded = System.Int32.MaxValue then dots
            elif crowded <= sl then 0
            else min dots ((crowded - sl) * line - cy)

        if dots = System.Int32.MaxValue then
            dots
        else
            max 0 (dots / 3 - 3)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let switchPrgOnly (state: BusState) (address: uint16) (value: byte) : bool =
        let kind = Mapper.prgWriteKind state.MapperLive address value

        if kind = PrgWrite.Other then
            false
        else
            if kind <> PrgWrite.Same then
                let next = Mapper.cpuWrite state.MapperLive state.CartridgeLive address value
                let mapped = LanguagePrimitives.PhysicalEquality state.PrgMapMapper state.MapperLive

                if LanguagePrimitives.PhysicalEquality state.CycleMapper state.MapperLive then
                    state.CycleMapper <- next

                state.MapperLive <- next

                if mapped && kind = PrgWrite.Keeps then
                    state.PrgMapMapper <- next
                else
                    state.RefreshPrgMap()

            state.DataBus <- value
            state.IdleTaint <- state.IdleTaint + 1
            true

    let replan (state: BusState) : unit =
        if state.PpuBudget = 0 && state.PpuDeferredLive && state.ApuBatchLive then
            state.PpuBudget <-
                CpuPpuSync.quietCycles state.Sync state.PpuLive state.Irq (Mapper.scanlineIrqLine state.MapperLive)

            if state.ApuBudget = 0 && Apu.irqAsserted state.ApuLive = state.Sync.LastApuIrq then
                state.ApuBudget <- apuQuiet state

            refreshLagLimit state

    let idleRoom (state: BusState) : int =
        state.Settle()

        if
            state.PpuDeferredLive
            && state.ApuBatchLive
            && not state.Tap.Active
            && not state.Cheats.Active
            && not state.Sync.InOamDma
            && not (dmcNeedsByte state)
        then
            let room =
                min (state.PpuBudget - 1 - state.PpuPending) (state.ApuBudget - 1 - state.ApuPending)

            if cycleWork state then
                min room (mapperIrqQuiet state)
            else
                room
        else
            0

    let skipIdleCycles (state: BusState) (cycles: int) : unit =
        state.Settle()
        state.PpuPending <- state.PpuPending + cycles
        state.ApuPending <- state.ApuPending + cycles

        if cycleWork state then
            Mapper.advanceCycleIrq state.MapperLive cycles

            if state.ExpansionLive then
                state.AdvanceExpansion cycles
#endif
