namespace FsNes.Core.Ppu

module PpuTiming =

    let VisibleLines = PpuState.VBlankScanline - 1
    let PostRenderLine = PpuState.VBlankScanline - 1
    let VBlankStartLine = PpuState.VBlankScanline
    let PreRenderLine = PpuState.PreRenderScanline

    [<Literal>]
    let CyclesPerLine = 341

    type ScanlinePhase =
        | Idle
        | BgRender
        | SpriteEval
        | Prefetch
        | Dummy

    let visiblePhase (cycle: int) : ScanlinePhase =
        match cycle with
        | 0 -> Idle
        | n when n <= 256 -> BgRender
        | n when n <= 320 -> SpriteEval
        | n when n <= 336 -> Prefetch
        | _ -> Dummy

    let private isRenderingEnabled (state: PpuState) =
        state.Mask &&& PpuState.MaskBgEnable <> 0uy
        || state.Mask &&& PpuState.MaskSprEnable <> 0uy

    [<Literal>]
    let private OddSkipDot = 338

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private oddFrameSkip (state: PpuState) (cycle': int) =
        cycle' = OddSkipDot
        && state.Scanline = PreRenderLine
        && (state.FrameCount &&& 1UL) = 1UL
        && isRenderingEnabled state

    let applyPreRender (state: PpuState) (cycle: int) : PpuState =
        if cycle >= 280 && cycle <= 304 && isRenderingEnabled state then
            state.V <- PpuBackground.copyVertical state.V state.T
            state
        else
            state

    let private wrapScanline (state: PpuState) : bool =
        let sl = state.Scanline + 1

        match sl with
        | n when n > PreRenderLine ->
            state.Cycle <- 0
            state.Scanline <- 0
            state.FrameCount <- state.FrameCount + 1UL
            PpuState.decayOpenBus state
            false
        | n when n = VBlankStartLine ->
            let nmi = state.Ctrl &&& PpuState.NmiEnable <> 0uy
            state.Cycle <- 0
            state.Scanline <- sl
            state.Status <- state.Status ||| PpuState.VBlankFlag
            state.FrameScrollX <- state.ScrollX
            state.FrameScrollY <- state.ScrollY
            state.FrameScrollNt <- state.Ctrl &&& 0x03uy
            nmi
        | n when n = PreRenderLine ->
            state.Cycle <- 0
            state.Scanline <- sl
            state.Status <- state.Status &&& ~~~PpuState.SpriteZeroHit &&& ~~~PpuState.SpriteOverflow
            false
        | n ->
            state.Cycle <- 0
            state.Scanline <- n
            false

    let advanceClock (state: PpuState) : bool =
        let cycle' = state.Cycle + 1

        if cycle' >= CyclesPerLine then
            wrapScanline state
        elif oddFrameSkip state cycle' then
            state.Cycle <- cycle' + 1
            false
        elif state.Scanline = PreRenderLine && cycle' = 1 then
            state.Cycle <- cycle'
            state.Status <- state.Status &&& ~~~PpuState.VBlankFlag
            false
        else
            state.Cycle <- cycle'
            false

    let dotsUntilEvent (state: PpuState) : int =
        let cy = state.Cycle

        if state.Scanline < VisibleLines then
            let next =
                if cy < 4 then 4
                elif cy < 256 then 256
                elif cy < 260 then 260
                elif cy < 324 then 324
                else CyclesPerLine - 1

            max 1 (next - cy)
        elif state.Scanline = PreRenderLine then
            let next =
                if cy < 1 then 1
                elif cy < 4 then 4
                elif cy < 260 then 260
                elif cy < 280 then 280
                elif cy < 304 then 304
                elif cy < 324 then 324
                elif cy < OddSkipDot then OddSkipDot
                else CyclesPerLine - 1

            max 1 (next - cy)
        else
            max 1 (CyclesPerLine - 1 - cy)

    let dotsUntilEventQuiet (state: PpuState) : int =
        let cy = state.Cycle

        if state.Scanline < VisibleLines then
            if cy < 256 then 256 - cy
            elif cy < 260 then 260 - cy
            else CyclesPerLine - cy
        elif state.Scanline = PreRenderLine then
            dotsUntilEvent state
        else
            CyclesPerLine - cy

    let dotsUntilVBlankOrFrame (state: PpuState) : int =
        let sl = state.Scanline
        let cy = state.Cycle

        if sl < VBlankStartLine then
            (VBlankStartLine - 1 - sl) * CyclesPerLine + CyclesPerLine - cy
        else
            max 1 ((PreRenderLine - sl) * CyclesPerLine + CyclesPerLine - 1 - cy)

    let dotsUntilScanlineNotify (state: PpuState) (line: int) : int =
        let sl = state.Scanline
        let cy = state.Cycle

        if line >= 0 && line < VisibleLines && (sl < line || (sl = line && cy < 256)) then
            (line - sl) * CyclesPerLine + 256 - cy
        else
            System.Int32.MaxValue

#if !FABLE_COMPILER
    let dotsUntilIrqClock (state: PpuState) (clocks: int) (cap: int) : int =
        if state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) = 0uy then
            System.Int32.MaxValue
        else
            let sl = state.Scanline
            let cy = state.Cycle

            let passed =
                if sl >= VisibleLines && sl <> PreRenderLine then 0
                elif cy < 4 then 0
                elif cy < 260 then 1
                elif cy < 324 then 2
                else 3

            let index = passed + (if clocks <= 1 then 0 else 3 * (clocks - 1) - 1)

            let lines =
                if sl < VisibleLines || sl = PreRenderLine then index / 3
                elif index < 3 then PreRenderLine - sl
                else -1

            let last =
                if sl < VisibleLines then
                    VisibleLines - 1
                else
                    PreRenderLine

            if lines < 0 || sl + lines > last then
                cap
            else
                let at =
                    match index % 3 with
                    | 0 -> 4
                    | 1 -> 260
                    | _ -> 324

                lines * (CyclesPerLine - 1) + at - cy

#endif
    let dotsUntilA12Schedule (state: PpuState) : int =
        if state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) = 0uy then
            System.Int32.MaxValue
        else
            let sl = state.Scanline
            let cy = state.Cycle
            let fetching = sl < VisibleLines || sl = PreRenderLine

            if fetching && cy < 4 then 4 - cy
            elif fetching && cy < 260 then 260 - cy
            elif fetching && cy < 324 then 324 - cy
            else CyclesPerLine - 1 - cy + 4

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let advanceClockMany (state: PpuState) (n: int) : bool =
        let cycle' = state.Cycle + n

        if cycle' >= CyclesPerLine then
            wrapScanline state
        elif oddFrameSkip state cycle' then
            state.Cycle <- cycle' + 1
            false
        elif state.Scanline = PreRenderLine && cycle' = 1 then
            state.Cycle <- cycle'
            state.Status <- state.Status &&& ~~~PpuState.VBlankFlag
            false
        else
            state.Cycle <- cycle'
            false

    let simulateAdvance (state: PpuState) (n: int) : PpuState =
        let rec loop s remaining =
            if remaining <= 0 then
                s
            else
                advanceClock s |> ignore
                loop s (remaining - 1)

        loop state n

    let private spriteSlotTile (state: PpuState) (slot: int) : byte =
        if state.Scanline = PreRenderLine then
            0xFFuy
        else
            let oam = state.Oam
            let mutable found = 0
            let mutable tile = 0xFFuy
            let mutable i = 0

            while i < 64 && found <= slot do
                let row = state.Scanline - int oam.[i * 4]

                if row >= 0 && row < 16 then
                    if found = slot then
                        tile <- oam.[i * 4 + 1]

                    found <- found + 1

                i <- i + 1

            tile

    let addressA12 (state: PpuState) : bool =
        let rendering =
            state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy
            && (state.Scanline < VisibleLines || state.Scanline = PreRenderLine)

        if not rendering then
            state.V &&& 0x1000us <> 0us
        else
            let dot = state.Cycle

            if dot = 0 || dot > 336 || (dot - 1) &&& 7 < 4 then
                false
            elif dot > 256 && dot <= 320 then
                if state.Ctrl &&& PpuState.CtrlSpriteSize <> 0uy then
                    spriteSlotTile state ((dot - 257) >>> 3) &&& 1uy <> 0uy
                else
                    state.Ctrl &&& PpuState.CtrlSpritePattern <> 0uy
            else
                state.Ctrl &&& PpuState.CtrlBgPattern <> 0uy
