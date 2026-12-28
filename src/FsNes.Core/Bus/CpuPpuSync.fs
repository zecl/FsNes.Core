namespace FsNes.Core.Bus

open FsNes.Core.Ppu
open FsNes.Core.Mapper

type CpuPpuSync =
    { mutable WantNmi: bool
      mutable LastNmi: bool
      mutable LastIrq: bool
      mutable LastApuIrq: bool
      mutable LastMapperIrq: bool
      mutable FreshNmi: bool
      mutable FreshIrq: bool
      mutable NmiDepth: int
      mutable BusAccessCount: int
      mutable InOamDma: bool }

module CpuPpuSync =

    let initial () =
        { WantNmi = false
          LastNmi = false
          LastIrq = false
          LastApuIrq = false
          LastMapperIrq = false
          FreshNmi = false
          FreshIrq = false
          NmiDepth = 0
          BusAccessCount = 0
          InOamDma = false }

    let clone (s: CpuPpuSync) : CpuPpuSync =
        { WantNmi = s.WantNmi
          LastNmi = s.LastNmi
          LastIrq = s.LastIrq
          LastApuIrq = s.LastApuIrq
          LastMapperIrq = s.LastMapperIrq
          FreshNmi = s.FreshNmi
          FreshIrq = s.FreshIrq
          NmiDepth = s.NmiDepth
          BusAccessCount = s.BusAccessCount
          InOamDma = s.InOamDma }

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let beginStep (sync: CpuPpuSync) (nmiPending: bool) =
        sync.BusAccessCount <- 0

        if nmiPending then
            sync.WantNmi <- false
            sync.NmiDepth <- sync.NmiDepth + 1

        sync

    let applyNmiUpdate (sync: CpuPpuSync) (update: NmiLatchUpdate) =
        match update with
        | NmiLatchUpdate.Unchanged -> sync
        | NmiLatchUpdate.Arm ->
            sync.WantNmi <- true
            sync
        | NmiLatchUpdate.Disarm ->
            sync.WantNmi <- false
            sync

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let runPpuTicks (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (cycles: int) : unit =
        let mutable remaining = cycles
#if !FABLE_COMPILER
        if not ppuBus.WantsScheduledA12 then
            while remaining > 0 do
                let n = min remaining (PpuTiming.dotsUntilEventQuiet ppu)

                if n > 1 then
                    irq.TickPpuMany(n - 1)

                let nmi = Ppu.stepManyQuiet ppu ppuBus n
                irq.TickPpu()

                sync.WantNmi <- sync.WantNmi || nmi
                remaining <- remaining - n
#endif

        while remaining > 0 do
            let n = min remaining (PpuTiming.dotsUntilEvent ppu)

            if n > 1 then
                irq.TickPpuMany(n - 1)

            let nmi = Ppu.stepMany ppu ppuBus n
            irq.TickPpu()

            sync.WantNmi <- sync.WantNmi || nmi
            remaining <- remaining - n

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let tickCpuCycle (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) : unit =
        sync.LastNmi <- sync.WantNmi
        sync.LastIrq <- irq.Pending
        runPpuTicks sync ppu ppuBus irq 3

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let tickBeforeAccess (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) : unit =
        tickCpuCycle sync ppu ppuBus irq
        sync.BusAccessCount <- sync.BusAccessCount + 1

#if !FABLE_COMPILER
    let private runVisibleLines (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (dots: int) : int =
        let mutable remaining = dots

        while ppu.Scanline < PpuTiming.VisibleLines
              && ppu.Cycle < 256
              && remaining >= PpuTiming.CyclesPerLine - ppu.Cycle do
            let cy = ppu.Cycle

            let skipped =
                if cy = 0 then
                    Ppu.runPlainLines ppu ppuBus (remaining / PpuTiming.CyclesPerLine)
                else
                    0

            if skipped > 0 then
                let dots = skipped * PpuTiming.CyclesPerLine
                irq.TickPpuMany dots
                remaining <- remaining - dots
            else
                irq.TickPpuMany(255 - cy)
                Ppu.finishVisibleLine ppu ppuBus
                irq.TickPpuMany(PpuTiming.CyclesPerLine - 255)
                remaining <- remaining - (PpuTiming.CyclesPerLine - cy)

        remaining

    let internal tickA12Lines (ppu: PpuState) (irq: Mmc3Irq) (lines: int) : unit =
        if ppu.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) = 0uy then
            irq.TickPpuMany(lines * PpuTiming.CyclesPerLine)
        else
            let bg, sprite = Ppu.bgA12 ppu, Ppu.spriteA12 ppu
            irq.TickPpuMany 3
            irq.NotifyAddress bg
            irq.TickPpuMany(260 - 4)
            irq.NotifyAddress sprite
            irq.TickPpuMany(324 - 260)
            irq.NotifyAddress bg
            irq.TickPpuMany(PpuTiming.CyclesPerLine - 323)

            if lines > 1 then
                if bg = sprite then
                    irq.TickPpuMany((lines - 1) * PpuTiming.CyclesPerLine)
                else
                    irq.ClockMany(lines - 1)

    let private runA12Lines (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (dots: int) : int =
        let mutable remaining = dots

        while ppu.Scanline < PpuTiming.VisibleLines
              && ppu.Cycle = 0
              && remaining >= PpuTiming.CyclesPerLine do
            let skipped = Ppu.runPlainLines ppu ppuBus (remaining / PpuTiming.CyclesPerLine)

            if skipped = 0 then
                Ppu.finishVisibleLine ppu ppuBus

            let lines = max skipped 1
            tickA12Lines ppu irq lines
            remaining <- remaining - lines * PpuTiming.CyclesPerLine

        remaining

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private catchUpA12 (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (dots: int) : unit =
        let toLine =
            if ppu.Cycle = 0 then
                0
            else
                min dots (PpuTiming.CyclesPerLine - ppu.Cycle)

        if toLine > 0 then
            runPpuTicks sync ppu ppuBus irq toLine

        let rest = runA12Lines ppu ppuBus irq (dots - toLine)

        if rest > 0 then
            runPpuTicks sync ppu ppuBus irq rest
#endif

    let catchUp (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (cpuCycles: int) : unit =
        if cpuCycles > 1 then
            let dots = 3 * (cpuCycles - 1)
#if FABLE_COMPILER
            runPpuTicks sync ppu ppuBus irq dots
#else
            if dots < PpuTiming.CyclesPerLine - 255 then
                runPpuTicks sync ppu ppuBus irq dots
            elif ppuBus.WantsScheduledA12 then
                catchUpA12 sync ppu ppuBus irq dots
            else
                let toLine =
                    if ppu.Cycle < 256 then
                        0
                    else
                        min dots (PpuTiming.CyclesPerLine - ppu.Cycle)

                if toLine > 0 then
                    runPpuTicks sync ppu ppuBus irq toLine

                let rest = runVisibleLines ppu ppuBus irq (dots - toLine)

                if rest > 0 then
                    runPpuTicks sync ppu ppuBus irq rest
#endif

        tickCpuCycle sync ppu ppuBus irq

    let quietCycles (sync: CpuPpuSync) (ppu: PpuState) (irq: Mmc3Irq) (scanlineIrq: int) : int =
        if sync.WantNmi <> sync.LastNmi || irq.Pending <> sync.LastIrq || irq.Delaying then
            1
        else
            let frame =
                min (PpuTiming.dotsUntilVBlankOrFrame ppu) (PpuTiming.dotsUntilScanlineNotify ppu scanlineIrq)

            let d =
                if irq.Enabled then
#if FABLE_COMPILER
                    min frame (PpuTiming.dotsUntilA12Schedule ppu)
#else
                    min frame (PpuTiming.dotsUntilIrqClock ppu irq.ClocksUntilIrq frame)
#endif
                else
                    frame

            (d + 2) / 3

    let endStep (sync: CpuPpuSync) (ppu: PpuState) (ppuBus: PpuBus) (irq: Mmc3Irq) (cpuCycles: int) : unit =
        let remaining = max 0 (cpuCycles - sync.BusAccessCount)

        let mutable n = remaining

        while n > 0 do
            tickCpuCycle sync ppu ppuBus irq
            n <- n - 1

    let consumeNmi sync = sync.LastNmi
