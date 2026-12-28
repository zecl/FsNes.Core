namespace FsNes.Core.Ppu

open FsNes.Core

module PpuBackground =


    let private coarseX (v: uint16) = int (v &&& 0x001Fus)
    let private coarseY (v: uint16) = int ((v &&& 0x03E0us) >>> 5)
    let private fineY (v: uint16) = int ((v &&& 0x7000us) >>> 12)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let nametableAddr (v: uint16) : uint16 = 0x2000us ||| (v &&& 0x0FFFus)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let attributeAddr (v: uint16) : uint16 =
        0x23C0us
        ||| (v &&& 0x0C00us)
        ||| ((v >>> 4) &&& 0x0038us)
        ||| ((v >>> 2) &&& 0x0007us)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let attributePalette (v: uint16) (attrByte: byte) : byte =
        let shift = ((coarseY v &&& 2) <<< 1) ||| (coarseX v &&& 2)
        (attrByte >>> shift) &&& 0x03uy

    let private bgPatternBase (ctrl: byte) : uint16 =
        if ctrl &&& PpuState.CtrlBgPattern <> 0uy then
            0x1000us
        else
            0x0000us

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let patternRowAddr (ctrl: byte) (tileIndex: byte) (row: int) (plane: int) : uint16 =
        bgPatternBase ctrl ||| (uint16 tileIndex <<< 4) ||| uint16 (row + plane * 8)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let incrementCoarseX (v: uint16) : uint16 =
        if v &&& 0x001Fus = 0x001Fus then
            (v &&& ~~~0x001Fus) ^^^ 0x0400us
        else
            v + 1us

    let incrementFineY (v: uint16) : uint16 =
        if v &&& 0x7000us <> 0x7000us then
            v + 0x1000us
        else
            let v' = v &&& ~~~0x7000us

            let cy = coarseY v'

            if cy = 29 then (v' &&& ~~~0x03E0us) ^^^ 0x0800us
            elif cy = 31 then v' &&& ~~~0x03E0us
            else v' + 0x0020us

    let copyHorizontal (v: uint16) (t: uint16) : uint16 =
        (v &&& ~~~0x041Fus) ||| (t &&& 0x041Fus)

    let copyVertical (v: uint16) (t: uint16) : uint16 =
        (v &&& ~~~0x7BE0us) ||| (t &&& 0x7BE0us)

    let private isRenderingEnabled (state: PpuState) =
        state.Mask &&& PpuState.MaskBgEnable <> 0uy
        || state.Mask &&& PpuState.MaskSprEnable <> 0uy

    let private needsBgLineWhenSkipping (state: PpuState) =
        state.Scanline = PpuState.VBlankScanline - 2
        || (let row = state.Scanline - (int (FastArray.itemUnchecked 0 state.Oam) + 1)

            row >= 0
            && row < (if state.Ctrl &&& PpuState.CtrlSpriteSize <> 0uy then
                          16
                      else
                          8))

    let private beginFetchIfNeeded (state: PpuState) (bus: PpuBus) : PpuState =
        if state.BgFetchTile >= 0 then
            state
        else
            if not bus.SkipPixels then
                PpuBgLine.fillPalette state bus

            state.BgFetchTile <- 0
            state.BgFetchV <- copyHorizontal state.V state.T
            bus.NotifyNametableFetch(nametableAddr state.BgFetchV)

            if bus.CaptureLines then
                let bgBase =
                    if state.Ctrl &&& PpuState.CtrlBgPattern <> 0uy then
                        0x1000us
                    else
                        0x0000us

                bus.CaptureLine(state.Scanline, state.BgFetchV, bgBase)

            state

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private fetchTile (state: PpuState) (bus: PpuBus) (tile: int) (named: uint16) (v: uint16) : uint16 =
        let tileIdx = bus.Read(nametableAddr named)
        let row = fineY v

        let struct (pal, lo, hi) =
            if bus.ExGraphics then
                let exByte = bus.ExRamAttr named

                struct (exByte >>> 6,
                        bus.ExAttrPattern(exByte, tileIdx, row, 0),
                        bus.ExAttrPattern(exByte, tileIdx, row, 1))
            else
                struct (attributePalette v (bus.Read(attributeAddr v)),
                        bus.ReadBgPattern(patternRowAddr state.Ctrl tileIdx row 0),
                        bus.ReadBgPattern(patternRowAddr state.Ctrl tileIdx row 1))

        PpuBgLine.storeTile state tile pal lo hi

        incrementCoarseX v

    let private fetchRange (state: PpuState) (bus: PpuBus) (first: int) (last: int) (v0: uint16) : uint16 =
        let next = PpuBgLine.fetchTiles state bus (bgPatternBase state.Ctrl) first last v0

        if next >= 0 then
            uint16 next
        else
            let mutable v = v0

            for tile in first..last do
                v <- fetchTile state bus tile v v

            v

    let catchUpFetch (state: PpuState) (bus: PpuBus) (upToTile: int) : PpuState =
        if not (isRenderingEnabled state) then
            state
        else
            let target = min upToTile 33

            if target <= 0 || state.BgFetchTile >= target then
                state
            else
                let s = beginFetchIfNeeded state bus
                let v = fetchRange s bus s.BgFetchTile (target - 1) s.BgFetchV

                s.BgFetchTile <- target
                s.BgFetchV <- v
                s

    let startFetch (state: PpuState) (bus: PpuBus) : unit =
        if isRenderingEnabled state then
            beginFetchIfNeeded state bus |> ignore

    let private decrementCoarseX (v: uint16) : uint16 =
        if v &&& 0x001Fus = 0us then
            (v ||| 0x001Fus) ^^^ 0x0400us
        else
            v - 1us

    [<Literal>]
    let private SerialIn = 2uy

    [<Literal>]
    let internal ShiftDelay = 2

    let private holdFrom (state: PpuState) (first: int) (loaded: int) : unit =
        for i in 0..15 do
            let at = first + i

            state.BgHeld.[i] <-
                if at < loaded then
                    state.BgSrcColorBit.[at] ||| (state.BgSrcPal.[at] <<< 2)
                else
                    SerialIn ||| (state.BgSrcPal.[loaded - 1] <<< 2)

    let holdShift (state: PpuState) (bus: PpuBus) : unit =
        let suppressed = bus.SuppressA12
        bus.SuppressA12 <- true
        let visible = state.Scanline < PpuState.VBlankScanline - 1

        if visible && state.Cycle + ShiftDelay < 256 then
            let first = state.Cycle + ShiftDelay
            let tiles = first / 8 + 2

            if state.BgFetchTile > tiles then
                state.BgFetchTile <- tiles
                state.BgFetchV <- decrementCoarseX state.BgFetchV

            holdFrom state first (tiles * 8)
        else
            let old =
                if state.BgFetchTile >= 0 then
                    state.BgFetchV
                else
                    decrementCoarseX state.BgFetchV

            let next = copyHorizontal state.V state.T

            let last = if state.BgFetchTile >= 0 then old else incrementCoarseX old
            fetchTile state bus 33 last last |> ignore

            if state.BgFetchTile < 0 then
                fetchTile state bus 32 old old |> ignore

            let after = incrementCoarseX next
            fetchTile state bus 34 next next |> ignore
            fetchTile state bus 35 after after |> ignore

            let shifted =
                if not visible && state.Scanline <> PpuState.PreRenderScanline then
                    16
                else
                    min 16 (max 0 (state.Cycle + ShiftDelay - 320))

            holdFrom state (256 + shifted) ((34 + shifted / 8) * 8)

        bus.SuppressA12 <- suppressed

    let resumeShift (state: PpuState) (bus: PpuBus) : unit =
        if state.Scanline < PpuState.VBlankScanline - 1 && state.Cycle + ShiftDelay < 256 then
            let first = state.Cycle + ShiftDelay
            beginFetchIfNeeded state bus |> ignore

            state.BgSrcColorBit.[first - 1] <- state.BgHeld.[0] &&& 3uy
            state.BgSrcPal.[first - 1] <- state.BgHeld.[0] >>> 2

            for i in 0..15 do
                let held = state.BgHeld.[i]
                state.BgSrcColorBit.[first + i] <- held &&& 3uy
                state.BgSrcPal.[first + i] <- held >>> 2

            state.BgFetchTile <- first / 8 + 2

    let isOpaqueAt (state: PpuState) (bus: PpuBus) (px: int) : bool =
        let at = px + int state.X
        let tile = at >>> 3

        if tile < state.BgFetchTile then
            state.BgSrcColorBit.[at] <> 0uy
        else
            let mutable v =
                if state.BgFetchTile >= 0 then
                    state.BgFetchV
                else
                    copyHorizontal state.V state.T

            for _ in max 0 state.BgFetchTile .. tile - 1 do
                v <- incrementCoarseX v

            let suppressed = bus.SuppressA12
            bus.SuppressA12 <- true
            let tileIdx = bus.Read(nametableAddr v)
            let row = fineY v

            let bits =
                if bus.ExGraphics then
                    let exByte = bus.ExRamAttr v

                    bus.ExAttrPattern(exByte, tileIdx, row, 0)
                    ||| bus.ExAttrPattern(exByte, tileIdx, row, 1)
                else
                    bus.ReadBgPattern(patternRowAddr state.Ctrl tileIdx row 0)
                    ||| bus.ReadBgPattern(patternRowAddr state.Ctrl tileIdx row 1)

            bus.SuppressA12 <- suppressed
            (int bits >>> (7 - (at &&& 7))) &&& 1 <> 0

    [<Literal>]
    let private FineXDelay = 2

    let keepFineX (state: PpuState) (next: int) : unit =
        let now = int state.X
        let shown = state.Cycle - FineXDelay

        if
            next <> now
            && shown > 0
            && state.BgFetchTile >= 0
            && state.Scanline < PpuState.VBlankScanline - 1
            && state.Cycle < 256
        then
            Array.blit state.BgSrcColorBit now state.BgSrcColorBit next shown
            Array.blit state.BgSrcPal now state.BgSrcPal next shown

    let stepScroll (state: PpuState) (v: uint16) : unit =
        state.V <- incrementFineY (incrementCoarseX v)

        if state.BgFetchTile >= 0 then
            state.BgFetchV <- incrementFineY (incrementCoarseX state.BgFetchV)

    [<Literal>]
    let private AddressDelay = 4

    let retargetFetch (state: PpuState) (bus: PpuBus) (v: uint16) : unit =
        if state.BgFetchTile >= 0 then
            let tile = state.BgFetchTile

            if (state.Cycle + AddressDelay) &&& 7 = 2 && tile < 33 && isRenderingEnabled state then
                let named = (v &&& 0xFF00us) ||| (state.BgFetchV &&& 0x00FFus)
                state.BgFetchV <- fetchTile state bus tile named v
                state.BgFetchTile <- tile + 1
            else
                state.BgFetchV <- v

    let renderScanline (state: PpuState) (bus: PpuBus) : PpuState =
        let baseIdx = state.Scanline * 256

        if state.Mask &&& PpuState.MaskBgEnable = 0uy then
            if not bus.SkipPixels then
                let colors = bus.Palette

                for px in 0 .. state.BackdropTo - 1 do
                    state.FrameBuffer.[baseIdx + px] <- colors.[int state.BackdropLine.[px]]

                let bgColor = colors.[int (PpuBackdrop.index state bus)]
                PpuBgLine.fillBackdrop state bus state.BackdropTo bgColor

            PpuBgLine.clearRow state

            if isRenderingEnabled state then
                let v = copyHorizontal state.V state.T
                state.BgFetchV <- incrementCoarseX v ^^^ 0x0400us
                state.V <- incrementFineY v

            state.BgFetchTile <- -1
            state
        else
            let s0 = beginFetchIfNeeded state bus
            let fineX = int s0.X
            let skip = bus.SkipPixels
            let wanted = not skip || needsBgLineWhenSkipping s0

            let lean = skip && bus.SuppressA12 && not bus.CaptureLines && not wanted

            let mutable v = s0.BgFetchV
            let mutable row = -1

            if lean then
                for _ in s0.BgFetchTile .. 32 do
                    v <- incrementCoarseX v
            else
                row <- PpuBgLine.fetchRow s0 bus (bgPatternBase s0.Ctrl)

                if row < 0 then
                    row <- PpuBgLine.joinRow s0 bus (fetchRange s0 bus s0.BgFetchTile 32 s0.BgFetchV)

                v <- PpuBgLine.rowNext bus row

            if bus.CaptureLines then
                bus.CaptureFetched(s0.Scanline, s0.BgSrcColorBit, s0.BgSrcPal)

            if not skip then
                PpuBgLine.drawLine s0 bus row fineX
            elif wanted then
                PpuBgLine.keepRow s0 bus row fineX

            s0.V <- incrementFineY v
            s0.BgFetchV <- v
            s0.BgFetchTile <- -1
            s0
