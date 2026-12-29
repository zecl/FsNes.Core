namespace FsNes.Core.Ppu

open FsNes.Core

module Ppu =

    let private renderPlain (state: PpuState) (bus: PpuBus) (scanline: int) =
        bus.NotifyScanline scanline
        bus.SuppressA12 <- bus.SuppressDuringRender

        let state1 = PpuBackground.renderScanline state bus

        let result =
            if state1.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy then
                PpuSprites.settleOverflow state1
                PpuSprites.drawLine state1 bus scanline

            state1

        bus.SuppressA12 <- false
        result

    let private runEnd (line: byte[]) (at: int) (upTo: int) : int =
#if FABLE_COMPILER
        let value = line.[at]
        let mutable px = at + 1

        while px < upTo && line.[px] = value do
            px <- px + 1

        px
#else
        match System.MemoryExtensions.IndexOfAnyExcept(System.ReadOnlySpan(line, at, upTo - at), line.[at]) with
        | -1 -> upTo
        | n -> at + n
#endif

    let private paint (frame: uint32[]) (at: int) (upTo: int) (value: uint32) : unit =
#if FABLE_COMPILER
        Array.fill frame at (upTo - at) value
#else
        System.Array.Fill(frame, value, at, upTo - at)
#endif

    let private tintLine (state: PpuState) (bus: PpuBus) (scanline: int) =
        let colors = bus.TintedColors
        let frame = state.FrameBuffer
        let tint = state.TintLine
        let line = scanline * 256
        let split = min 256 (max 0 state.TintedTo)
        let mutable at = 0

        while at < 256 do
            let upTo = if at < split then runEnd tint at split else 256
            let mask = int (if at < split then tint.[at] else state.Mask)
            let emphasis = (mask >>> 5) <<< 6
            let keep = if mask &&& 1 <> 0 then 0x30 else -1

            for px in line + at .. line + upTo - 1 do
                frame.[px] <- colors.[emphasis ||| (int frame.[px] &&& keep)]

            at <- upTo

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private renderTinted (state: PpuState) (bus: PpuBus) (scanline: int) =
        bus.DrawIndexes true
        PpuBgLine.fillPalette state bus
        let result = renderPlain state bus scanline
        bus.DrawIndexes false
        tintLine state bus scanline
#if !FABLE_COMPILER
        bus.ForgetLine scanline
#endif
        result

    let private Layers = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable

    let private hideBackground (state: PpuState) (bus: PpuBus) (scanline: int) =
        let line = scanline * 256
        let colors = bus.Palette
        let off = colors.[int (PpuBackdrop.index state bus)]
        let zero = colors.[int (bus.Read 0x3F00us &&& 0x3Fuy)]
        let tint = state.TintLine
        let frame = state.FrameBuffer
        let backdrop = state.BackdropLine
        let mutable at = 0

        while at < 256 do
            let mask = tint.[at]
            let upTo = runEnd tint at 256

            let hidden =
                if mask &&& PpuState.MaskBgEnable = 0uy then upTo
                elif mask &&& PpuState.MaskBgLeftClip = 0uy then min upTo 8
                else at

            if hidden > at then
                FastArray.fillBytes state.BgLine at (hidden - at) 0uy

                if not bus.SkipPixels then
                    if mask &&& Layers <> 0uy then
                        paint frame (line + at) (line + hidden) zero
                    else
                        let kept = max at (min hidden state.BackdropTo)

                        for px in at .. kept - 1 do
                            frame.[line + px] <- colors.[int backdrop.[px]]

                        paint frame (line + kept) (line + hidden) off

            at <- upTo

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private renderPieces (state: PpuState) (bus: PpuBus) (scanline: int) =
        let last = state.Mask
        let v = state.V
        PpuState.keepMask state last 256
        let mutable seen = PpuState.MaskBgLeftClip ||| PpuState.MaskSprLeftClip

        let mutable at = 0

        while at < 256 do
            seen <- seen ||| state.TintLine.[at]
            at <- runEnd state.TintLine at 256

        let run = seen ||| (last &&& Layers)
        let tints = seen &&& PpuState.MaskTint <> 0uy
        bus.NotifyScanline scanline
        bus.SuppressA12 <- bus.SuppressDuringRender

        if not bus.SkipPixels then
            if tints then
                bus.DrawIndexes true

            PpuBgLine.fillPalette state bus

        state.Mask <- run
        PpuBackground.renderScanline state bus |> ignore
        let next = state.V
        state.V <- v
        state.Mask <- last
        hideBackground state bus scanline
        state.Mask <- run

        if seen &&& Layers <> 0uy then
            PpuSprites.settleOverflow state

        if run &&& Layers <> 0uy then
            PpuSprites.drawLine state bus scanline

        state.Mask <- last

        if last &&& Layers <> 0uy && not (PpuSprites.resumedPastPicking state scanline) then
            state.V <- next

        if tints && not bus.SkipPixels then
            bus.DrawIndexes false
            tintLine state bus scanline

#if !FABLE_COMPILER
        bus.ForgetLine scanline
#endif
        bus.SuppressA12 <- false
        state

    let private renderVisibleScanline (state: PpuState) (bus: PpuBus) (scanline: int) =
        let result =
            if state.TintedTo > 0 then
                renderPieces state bus scanline
            elif state.Mask &&& PpuState.MaskTint <> 0uy && not bus.SkipPixels then
                renderTinted state bus scanline
            else
                renderPlain state bus scanline

        state.TintedTo <- 0
        state.BackdropTo <- 0
        result

    let internal bgA12 (state: PpuState) : uint16 =
        if state.Ctrl &&& PpuState.CtrlBgPattern <> 0uy then
            0x1000us
        else
            0x0000us

    let internal spriteA12 (state: PpuState) : uint16 =
        if state.Ctrl &&& PpuState.CtrlSpritePattern <> 0uy then
            0x1000us
        else
            0x0000us

    let private emitA12Schedule (state: PpuState) (bus: PpuBus) =
        if state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy then
            match state.Cycle with
            | 4 -> bus.NotifyA12(bgA12 state)
            | 260 -> bus.NotifyA12(spriteA12 state)
            | 324 -> bus.NotifyA12(bgA12 state)
            | _ -> ()

    let processDotEvents (state: PpuState) (bus: PpuBus) : bool =
        let sl = state.Scanline

#if FABLE_COMPILER
        if sl < PpuTiming.VisibleLines || sl = PpuTiming.PreRenderLine then
#else
        if
            bus.WantsScheduledA12
            && (state.Cycle = 4 || state.Cycle = 260 || state.Cycle = 324)
            && (sl < PpuTiming.VisibleLines || sl = PpuTiming.PreRenderLine)
        then
#endif
            emitA12Schedule state bus

        match sl, state.Cycle with
        | s, 256 when s < PpuTiming.VisibleLines ->
            renderVisibleScanline state bus s |> ignore
            false
        | s, 260 when s < PpuTiming.VisibleLines || s = PpuTiming.PreRenderLine ->
            if state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy then
                state.OamAddr <- 0uy

                if s = PpuTiming.PreRenderLine then
                    PpuSprites.smearOam state

            if s = PpuTiming.PreRenderLine then
                PpuSprites.forgetStart state

            false
        | s, _ when s = PpuTiming.PreRenderLine ->
            PpuTiming.applyPreRender state state.Cycle |> ignore
            false
        | _ -> false

    let step (state: PpuState) (bus: PpuBus) : bool =
        let nmi = PpuTiming.advanceClock state
        let nmi2 = processDotEvents state bus
        nmi || nmi2

    let stepMany (state: PpuState) (bus: PpuBus) (n: int) : bool =
        let nmi = PpuTiming.advanceClockMany state n
        let nmi2 = processDotEvents state bus
        nmi || nmi2

#if !FABLE_COMPILER
    let stepManyQuiet (state: PpuState) (bus: PpuBus) (n: int) : bool =
        let nmi = PpuTiming.advanceClockMany state n
        let c = state.Cycle

        if c = 256 || c = 260 || state.Scanline = PpuTiming.PreRenderLine then
            processDotEvents state bus |> ignore

        nmi

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private runSpriteLine (state: PpuState) (bus: PpuBus) (bgBase: int) (v0: uint16) (clipped: bool) : int =
        let line = state.Scanline
        let fineX = int state.X
        let top = int state.Oam.[0] + 1
        bus.LookSprites state

        let same =
            if state.Status &&& PpuState.SpriteZeroHit = 0uy && line >= top && line < top + 16 then
                -1
            elif bus.AreSpritesMoved line && not (PpuSprites.areSpritesSame state bus line) then
                -1
            else
                bus.SameSpriteRow(line, bgBase, v0, fineX, clipped)

        if same >= 0 then
            same
        else
            let row = PpuBgLine.rowAt state bus bgBase v0

            if bus.KeepsLine(line, state.FrameBuffer, row, fineX, clipped) then
                PpuBgLine.keepRow state bus row fineX
            else
                PpuBgLine.drawRow state bus line row fineX clipped

            PpuSprites.drawLine state bus line
            bus.KeepPlaces(line, state.SpriteSlots)
            row

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private runChangedLine
        (state: PpuState)
        (bus: PpuBus)
        (line: int)
        (bgBase: int)
        (v0: uint16)
        (clipped: bool)
        : int =
        if FastArray.itemUnchecked line state.OamNearby <> 0uy then
            state.Scanline <- line
            runSpriteLine state bus bgBase v0 clipped
        else
            let fineX = int state.X
            let row = PpuBgLine.rowAt state bus bgBase v0

            if not (bus.KeepsLine(line, state.FrameBuffer, row, fineX, clipped)) then
                PpuBgLine.drawRow state bus line row fineX clipped

            row

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private runOtherLine
        (state: PpuState)
        (bus: PpuBus)
        (line: int)
        (bgBase: int)
        (v0: uint16)
        (clipped: bool)
        (plain: bool)
        (seen: int64)
        : uint16 =
        let same =
            if plain then
                bus.SameRow(line, bgBase, v0, int state.X, clipped)
            else
                -1

        let row =
            if same >= 0 then
                same
            else
                runChangedLine state bus line bgBase v0 clipped

        if plain then
            bus.SeeLine(line, seen)

        bus.BgRowNext row

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private runFlippingLine
        (state: PpuState)
        (bus: PpuBus)
        (line: int)
        (bgBase: int)
        (v0: uint16)
        (clipped: bool)
        : uint16 =
        let fineX = int state.X
        let row = PpuBgLine.latchedRow state bus bgBase v0
        bus.KeepsLine(line, state.FrameBuffer, row, fineX, clipped) |> ignore
        PpuBgLine.drawRow state bus line row fineX clipped

        if FastArray.itemUnchecked line state.OamNearby <> 0uy then
            state.Scanline <- line
            PpuSprites.drawLine state bus line

        bus.BgRowNext row

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    let private runLatchedLines (state: PpuState) (bus: PpuBus) (limit: int) : int =
        PpuBgLine.fillPalette state bus
        bus.SuppressA12 <- true

        let first = state.Scanline

        let upTo =
            min (min (first + limit) (PpuState.VBlankScanline - 2)) (PpuSprites.nextLatchLine state first)

        let bgBase = int (bgA12 state)
        let fineX = int state.X
        let clipped = state.Mask &&& PpuState.MaskBgLeftClip = 0uy
        let mutable seen = bus.LatchedLinesSeen(bgBase, fineX, clipped)
        let mutable v = state.V
        let mutable next = state.BgFetchV
        let mutable line = first

        while line < upTo do
            let v0 = PpuBackground.copyHorizontal v state.T
            let now = seen ||| (int64 (v0 &&& 0x7FFFus) <<< 4)
            let plain = FastArray.itemUnchecked line state.OamNearby = 0uy

            if plain && bus.IsLineSame(line, now) then
                next <- PpuBgLine.nextLineV v0

                if bus.LeaveLatch(line, bgBase) then
                    seen <- bus.LatchedLinesSeen(bgBase, fineX, clipped)
            elif bus.FlipsLatch(bgBase, v0) then
                next <- runFlippingLine state bus line bgBase v0 clipped

                if plain then
                    bus.SeeLine(line, now)
                    bus.KeepLatch(line, bgBase)

                seen <- bus.LatchedLinesSeen(bgBase, fineX, clipped)
            else
                next <- runOtherLine state bus line bgBase v0 clipped plain now
                bus.KeepLatch(line, bgBase)

            v <- PpuBackground.incrementFineY next
            line <- line + 1

        state.V <- v
        state.BgFetchV <- next
        bus.SuppressA12 <- false

        if line > first then
            state.Scanline <- line

        line - first

    let runPlainLines (state: PpuState) (bus: PpuBus) (limit: int) : int =
        if not (PpuBgLine.runsPlainly state bus) then
            0
        elif bus.FollowsLatch then
            runLatchedLines state bus limit
        else
            PpuBgLine.fillPalette state bus
            bus.SuppressA12 <- true

            let first = state.Scanline
            let upTo = min (first + limit) (PpuState.VBlankScanline - 2)
            let bgBase = int (bgA12 state)
            let fineX = int state.X
            let clipped = state.Mask &&& PpuState.MaskBgLeftClip = 0uy
            let seen = bus.LinesSeen(bgBase, fineX, clipped)
            let t = state.T
            let mutable v = state.V
            let mutable next = state.BgFetchV
            let mutable line = first

            while line < upTo do
                let v0 = PpuBackground.copyHorizontal v t
                let seen = seen ||| (int64 (v0 &&& 0x7FFFus) <<< 4)
                let plain = FastArray.itemUnchecked line state.OamNearby = 0uy

                if plain && bus.IsLineSame(line, seen) then
                    next <- PpuBgLine.nextLineV v0
                else
                    next <- runOtherLine state bus line bgBase v0 clipped plain seen

                v <- PpuBackground.incrementFineY next
                line <- line + 1

            state.V <- v
            state.BgFetchV <- next

            bus.SuppressA12 <- false

            if line > first then
                state.Scanline <- line

            line - first

    let finishVisibleLine (state: PpuState) (bus: PpuBus) : unit =
        let line = state.Scanline
        state.Cycle <- 256
        renderVisibleScanline state bus line |> ignore

        if state.Mask &&& Layers <> 0uy then
            state.OamAddr <- 0uy

        state.Cycle <- 0
        state.Scanline <- line + 1
#endif

    let tick (state: PpuState) (bus: PpuBus) (ppuCycles: int) : PpuState * bool =
        let rec loop anyNmi remaining =
            if remaining <= 0 then
                (state, anyNmi)
            else
                let nmi = step state bus
                loop (anyNmi || nmi) (remaining - 1)

        loop false ppuCycles
