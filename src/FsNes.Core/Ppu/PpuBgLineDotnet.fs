namespace FsNes.Core.Ppu

#if !FABLE_COMPILER
open FsNes.Core
open System.Runtime.Intrinsics
open System.Runtime.Intrinsics.X86
open System.Runtime.InteropServices

module PpuBgLine =

    let private needsBgLine (state: PpuState) =
        state.Scanline = PpuState.VBlankScanline - 2
        || not (PpuState.hasNoSprite state state.Scanline)

    let private splitPlanes (colors: System.ReadOnlySpan<uint32>) (planes: System.Span<byte>) : unit =
        let byPlane =
            Vector128.Create(0uy, 4uy, 8uy, 12uy, 1uy, 5uy, 9uy, 13uy, 2uy, 6uy, 10uy, 14uy, 3uy, 7uy, 11uy, 15uy)

        let c0 =
            Ssse3.Shuffle(Vector128.Create<uint32>(colors.Slice(0, 4)).AsByte(), byPlane).AsUInt32()

        let c1 =
            Ssse3.Shuffle(Vector128.Create<uint32>(colors.Slice(4, 4)).AsByte(), byPlane).AsUInt32()

        let c2 =
            Ssse3.Shuffle(Vector128.Create<uint32>(colors.Slice(8, 4)).AsByte(), byPlane).AsUInt32()

        let c3 =
            Ssse3.Shuffle(Vector128.Create<uint32>(colors.Slice(12, 4)).AsByte(), byPlane).AsUInt32()

        let low01 = Sse2.UnpackLow(c0, c1).AsUInt64()
        let low23 = Sse2.UnpackLow(c2, c3).AsUInt64()
        let high01 = Sse2.UnpackHigh(c0, c1).AsUInt64()
        let high23 = Sse2.UnpackHigh(c2, c3).AsUInt64()
        let plane0 = Sse2.UnpackLow(low01, low23).AsByte()
        let plane1 = Sse2.UnpackHigh(low01, low23).AsByte()
        let plane2 = Sse2.UnpackLow(high01, high23).AsByte()
        let plane3 = Sse2.UnpackHigh(high01, high23).AsByte()

        let shared =
            Vector128.Create(0uy, 1uy, 2uy, 3uy, 0uy, 5uy, 6uy, 7uy, 0uy, 9uy, 10uy, 11uy, 0uy, 13uy, 14uy, 15uy)

        Vector128.CopyTo(Ssse3.Shuffle(plane0, shared), planes)
        Vector128.CopyTo(Ssse3.Shuffle(plane1, shared), planes.Slice 16)
        Vector128.CopyTo(Ssse3.Shuffle(plane2, shared), planes.Slice 32)
        Vector128.CopyTo(Ssse3.Shuffle(plane3, shared), planes.Slice 48)

    let fillPalette (state: PpuState) (bus: PpuBus) : unit =
        if bus.RefreshBgPalette(state.BgPalBuf, state.FrameCount) && Ssse3.IsSupported then
            splitPlanes (System.ReadOnlySpan<uint32>(state.BgPalBuf, 0, 32)) (System.Span<byte>(bus.BgPlanes, 0, 64))

    let private spreadBits: uint64[] =
        Array.init 256 (fun b ->
            let mutable r = 0UL

            for i in 0..7 do
                if (b >>> (7 - i)) &&& 1 <> 0 then
                    r <- r ||| (1UL <<< (8 * i))

            r)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let storeTile (state: PpuState) (tile: int) (pal: byte) (lo: byte) (hi: byte) : unit =
        let o = tile * 8

        System.Buffers.Binary.BinaryPrimitives.WriteUInt64LittleEndian(
            System.Span<byte>(state.BgSrcColorBit, o, 8),
            spreadBits.[int lo] ||| (spreadBits.[int hi] <<< 1)
        )

        System.Buffers.Binary.BinaryPrimitives.WriteUInt64LittleEndian(
            System.Span<byte>(state.BgSrcPal, o, 8),
            uint64 pal * 0x0101010101010101UL
        )

    let internal fetchTiles
        (state: PpuState)
        (bus: PpuBus)
        (bgBase: uint16)
        (first: int)
        (last: int)
        (v: uint16)
        : int =
        if not bus.FastBgFetch then
            if bus.FastExFetch then
                int (bus.FetchExTiles(v, first, last, spreadBits, state.BgSrcColorBit, state.BgSrcPal))
            elif bus.FastLatchFetch then
                int (bus.FetchLatchedTiles(int bgBase, v, first, last, spreadBits, state.BgSrcColorBit, state.BgSrcPal))
            else
                -1
        elif first = 0 && last = 32 then
            int (bus.FetchBgLine(int bgBase, v, spreadBits, state.BgSrcColorBit, state.BgSrcPal))
        else
            int (bus.FetchBgTiles(int bgBase, v, first, last, spreadBits, state.BgSrcColorBit, state.BgSrcPal))

    let internal rowAt (state: PpuState) (bus: PpuBus) (bgBase: int) (v0: uint16) : int =
        bus.FetchBgRow(bgBase, v0, spreadBits, state.BgSrcColorBit, state.BgSrcPal)

    let internal latchedRow (state: PpuState) (bus: PpuBus) (bgBase: int) (v0: uint16) : int =
        let next =
            bus.FetchLatchedTiles(bgBase, v0, 0, 32, spreadBits, state.BgSrcColorBit, state.BgSrcPal)

        bus.JoinBgRow(next, state.BgSrcColorBit, state.BgSrcPal)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let internal fetchRow (state: PpuState) (bus: PpuBus) (bgBase: uint16) : int =
        if state.BgFetchTile = 0 && bus.FastBgFetch && not bus.CaptureLines then
            rowAt state bus (int bgBase) state.BgFetchV
        elif state.BgFetchTile = 0 && bus.FastExFetch && not bus.CaptureLines then
            bus.FetchExRow(state.BgFetchV, spreadBits, state.BgSrcColorBit, state.BgSrcPal)
        else
            -1

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let internal joinRow (state: PpuState) (bus: PpuBus) (next: uint16) : int =
        bus.JoinBgRow(next, state.BgSrcColorBit, state.BgSrcPal)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let internal rowNext (bus: PpuBus) (row: int) : uint16 = bus.BgRowNext row

    let internal fillBackdrop (state: PpuState) (bus: PpuBus) (from: int) (color: uint32) : unit =
        bus.ForgetLine state.Scanline
        System.Span<uint32>(state.FrameBuffer, state.Scanline * 256 + from, 256 - from).Fill color

    let internal clearRow (state: PpuState) : unit = System.Array.Clear state.BgLine

    let private keepOpaque (row: System.ReadOnlySpan<byte>) (line: System.Span<byte>) =
        let mutable px = 0

        while px < 256 do
            let raw = Vector128.Create<byte>(row.Slice(px, 16))
            Vector128.CopyTo(Vector128.BitwiseAnd(raw, Vector128.Create 3uy), line.Slice(px, 16))
            px <- px + 16

    let private drawRowSsse3
        (row: System.ReadOnlySpan<byte>)
        (line: System.Span<byte>)
        (planes: System.ReadOnlySpan<byte>)
        (dst: System.Span<uint32>)
        =
        if row.Length < 256 || line.Length < 256 || dst.Length < 256 then
            invalidArg (nameof row) "256"

        let rowAt = &MemoryMarshal.GetReference row
        let lineAt = &MemoryMarshal.GetReference line
        let dstAt = &MemoryMarshal.GetReference dst
        let plane0 = Vector128.Create<byte>(planes)
        let plane1 = Vector128.Create<byte>(planes.Slice 16)
        let plane2 = Vector128.Create<byte>(planes.Slice 32)
        let plane3 = Vector128.Create<byte>(planes.Slice 48)
        let mask = Vector128.Create 3uy
        let mutable px = 0

        while px < 256 do
            let at = unativeint px
            let idx = Vector128.LoadUnsafe(&rowAt, at)
            Vector128.StoreUnsafe(Sse2.And(idx, mask), &lineAt, at)
            let b0 = Ssse3.Shuffle(plane0, idx)
            let b1 = Ssse3.Shuffle(plane1, idx)
            let b2 = Ssse3.Shuffle(plane2, idx)
            let b3 = Ssse3.Shuffle(plane3, idx)
            let low10 = Sse2.UnpackLow(b0, b1).AsUInt16()
            let low32 = Sse2.UnpackLow(b2, b3).AsUInt16()
            let high10 = Sse2.UnpackHigh(b0, b1).AsUInt16()
            let high32 = Sse2.UnpackHigh(b2, b3).AsUInt16()
            Vector128.StoreUnsafe(Sse2.UnpackLow(low10, low32).AsUInt32(), &dstAt, at)
            Vector128.StoreUnsafe(Sse2.UnpackHigh(low10, low32).AsUInt32(), &dstAt, at + 4un)
            Vector128.StoreUnsafe(Sse2.UnpackLow(high10, high32).AsUInt32(), &dstAt, at + 8un)
            Vector128.StoreUnsafe(Sse2.UnpackHigh(high10, high32).AsUInt32(), &dstAt, at + 12un)
            px <- px + 16

    let internal keepRow (state: PpuState) (bus: PpuBus) (row: int) (fineX: int) : unit =
        keepOpaque (bus.BgRowPixels(row, fineX)) (System.Span<byte>(state.BgLine, 0, 256))

    let internal drawLine (state: PpuState) (bus: PpuBus) (row: int) (fineX: int) : unit =
        let palBuf = state.BgPalBuf
        let line = System.Span<byte>(state.BgLine, 0, 256)
        let pixels = bus.BgRowPixels(row, fineX)
        let fb = System.Span<uint32>(state.FrameBuffer, state.Scanline * 256, 256)
        let pb = System.ReadOnlySpan<uint32>(palBuf, 0, 32)
        let bgv = Vector128.Create palBuf.[0]

        if Ssse3.IsSupported then
            let clipped = state.Mask &&& PpuState.MaskBgLeftClip = 0uy
            let shown = bus.ShowsBgPalette palBuf

            if shown && bus.KeepsLine(state.Scanline, state.FrameBuffer, row, fineX, clipped) then
                if needsBgLine state then
                    keepOpaque pixels line
            else
                if not shown then
                    bus.ForgetLine state.Scanline
                    splitPlanes pb (System.Span<byte>(bus.BgPlanes, 0, 64))
                    bus.ForgetBgPalette()

                drawRowSsse3 pixels line (System.ReadOnlySpan<byte>(bus.BgPlanes, 0, 64)) fb

                if clipped then
                    Vector128.CopyTo(bgv, fb)
                    Vector128.CopyTo(bgv, fb.Slice 4)
        else
            keepOpaque pixels line

            let start =
                if state.Mask &&& PpuState.MaskBgLeftClip = 0uy then
                    Vector128.CopyTo(bgv, fb)
                    Vector128.CopyTo(bgv, fb.Slice 4)
                    8
                else
                    0

            let mutable px = start

            while px < 256 do
                let raw =
                    System.Buffers.Binary.BinaryPrimitives.ReadUInt64LittleEndian(pixels.Slice(px, 8))

                let c = raw &&& 0x0303030303030303UL
                let d = fb.Slice(px, 8)

                if c = 0UL then
                    Vector128.CopyTo(bgv, d)
                    Vector128.CopyTo(bgv, d.Slice 4)
                else
                    let nz = (c ||| (c >>> 1)) &&& 0x0101010101010101UL
                    let idx = raw &&& (nz * 0xFFUL)
                    d.[0] <- pb.[int idx &&& 0x1F]
                    d.[1] <- pb.[int (idx >>> 8) &&& 0x1F]
                    d.[2] <- pb.[int (idx >>> 16) &&& 0x1F]
                    d.[3] <- pb.[int (idx >>> 24) &&& 0x1F]
                    d.[4] <- pb.[int (idx >>> 32) &&& 0x1F]
                    d.[5] <- pb.[int (idx >>> 40) &&& 0x1F]
                    d.[6] <- pb.[int (idx >>> 48) &&& 0x1F]
                    d.[7] <- pb.[int (idx >>> 56) &&& 0x1F]

                px <- px + 8

    let internal runsPlainly (state: PpuState) (bus: PpuBus) : bool =
        Ssse3.IsSupported
        && state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskTint) = PpuState.MaskBgEnable
        && state.TintedTo = 0
        && state.BackdropTo = 0
        && state.BgFetchTile < 0
        && System.Object.ReferenceEquals(state.OamIndexFor, state.Oam)
        && state.OamAddr = 0uy
        && FastArray.itemUnchecked PpuState.HeldInUse state.SprHeld = 0uy
        && FastArray.itemUnchecked PpuState.HeldStarted state.SprHeld = 0uy
        && (not state.OamCrowded || state.Status &&& PpuState.SpriteOverflow <> 0uy)
        && bus.CanSkipLines state.FrameBuffer

    let internal nextLineV (v: uint16) : uint16 =
        if v &&& 0x001Fus = 0x001Fus then
            v &&& ~~~0x001Fus
        else
            (v ^^^ 0x0400us) + 1us

    let internal drawRow (state: PpuState) (bus: PpuBus) (line: int) (row: int) (fineX: int) (clipped: bool) : unit =
        let frame = System.Span<uint32>(state.FrameBuffer, line * 256, 256)

        drawRowSsse3
            (bus.BgRowPixels(row, fineX))
            (System.Span<byte>(state.BgLine, 0, 256))
            (System.ReadOnlySpan<byte>(bus.BgPlanes, 0, 64))
            frame

        if clipped then
            let back = Vector128.Create state.BgPalBuf.[0]
            Vector128.CopyTo(back, frame)
            Vector128.CopyTo(back, frame.Slice 4)
#endif
