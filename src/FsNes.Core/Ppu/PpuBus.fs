namespace FsNes.Core.Ppu

open FsNes.Core
#if !FABLE_COMPILER
open System.Runtime.InteropServices
open System.Runtime.Intrinsics
#endif

#if !FABLE_COMPILER
module internal KeptRows =
    [<Literal>]
    let Joined = 256

    [<Literal>]
    let JoinedAt = 0x8000

    [<Literal>]
    let FewTiles = 8

open KeptRows
#endif

type PpuBus(chrData: byte[], mirror: NametableMirror, chrRamSize: int, cartRamSize: int) =
    let memory = PpuMemory(mirror)

    let isChrRam = chrData.Length = 0

    let chr =
        if isChrRam then
            Array.zeroCreate<byte> chrRamSize
        elif cartRamSize > 0 then
            Array.append chrData (Array.zeroCreate<byte> cartRamSize)
        else
            chrData

    let writableFrom = if isChrRam then 0 else chrData.Length

    let ntWritableFrom =
        if cartRamSize > 0 then
            chrData.Length
        else
            System.Int32.MaxValue

    let chrBanks = Array.init 8 (fun i -> i * 0x400)
    let splitBanks = Array.zeroCreate<int> 8
    let mutable bgBanks = chrBanks
    let mutable dataFromBg = false

    let mutable skipPixels = false
    let mutable onAddress: uint16 -> unit = ignore
    let mutable onScheduledAddress: uint16 -> unit = ignore
#if !FABLE_COMPILER
    let mutable wantsScheduledA12 = false
#endif

    let mutable onChrFetched: uint16 -> unit = ignore
    let mutable watchesFetch = false
    let mutable watchesChr = false
#if !FABLE_COMPILER
    let mutable followsLatch = false
    let mutable latchSelection: int -> int = fun _ -> 0
    let latchAfter = Array.zeroCreate<int> 240
#endif

    let mutable protectPattern: byte[] = Array.empty
    let mutable activeChr = chr

#if !FABLE_COMPILER
    let maskOf (a: byte[]) =
        if a.Length > 0 && a.Length &&& (a.Length - 1) = 0 then
            a.Length - 1
        else
            -1

    let chrMask = maskOf chr
    let mutable activeChrMask = chrMask

    let mutable chrChanges = 0L
    let mutable chrSwaps = 0L
    let redrawn = Array.create 8 -1
    let mutable redraws = 0L
    let mutable redrawsSeen = 0L

    let chrPages =
        if chr.Length &&& 0x3FF = 0 then
            Array.zeroCreate<int64> (chr.Length >>> 10)
        else
            Array.empty

    let chrSlices = Array.zeroCreate<int64> (chrPages.Length * 8)

    let sliceChanges (first: int) (slice: int) : int64 =
        let mutable sum = chrSwaps
        let mutable whole = chrPages.Length > 0

        for slot in first .. first + 3 do
            let bank = chrBanks.[slot]

            if whole && bank >= 0 && bank &&& 0x3FF = 0 then
                sum <- sum + chrSlices.[(bank >>> 10) % chrPages.Length * 8 + slice]
            else
                whole <- false

        if whole then sum else -1L - chrChanges

    let changesIn (first: int) (count: int) : int64 =
        let mutable sum = chrSwaps
        let mutable whole = chrPages.Length > 0

        for slot in first .. first + count - 1 do
            let bank = chrBanks.[slot]

            if whole && bank >= 0 && bank &&& 0x3FF = 0 then
                sum <- sum + chrPages.[(bank >>> 10) % chrPages.Length]
            else
                whole <- false

        if whole then sum else -1L - chrChanges

    let swapChr () =
        chrChanges <- chrChanges + 1L
        chrSwaps <- chrSwaps + 1L
        redraws <- redraws + int64 redrawn.Length + 1L

    let rowTables = Array.create 256 -1
    let rowChanges = Array.zeroCreate<int64> 256
    let rowPages = Array.zeroCreate<int64> 256
    let rowRedraws = Array.zeroCreate<int64> 256
    let rowStale = Array.create 256 System.UInt64.MaxValue
    let rowBanks = Array.zeroCreate<int> (256 * 4)
    let rowSlots = Array.zeroCreate<int> 256
    let rowSlotsAt = Array.create 256 -1
    let rowTiles = Array.zeroCreate<uint64> (256 * 96 + 33)
    let rowNext = Array.zeroCreate<uint16> 257
    let rowSeen = Array.create 256 -1L
    let rowV = Array.create 256 -1
    let exRowV = Array.create 256 -1
    let exRowChanges = Array.zeroCreate<int64> 256
    let exRowNames = Array.zeroCreate<byte> (256 * 33)
    let exRowLooks = Array.zeroCreate<byte> (256 * 33)
    let shownRam = Array.zeroCreate<byte> 32
    let bgPlanes = Array.zeroCreate<byte> 64
    let mutable shownTo: uint32[] = Unchecked.defaultof<uint32[]>
    let mutable shownColors: uint32[] = Unchecked.defaultof<uint32[]>
    let mutable shownFrame = 0UL
    let rowStamp = Array.init 256 (fun i -> int64 i + 1L)
    let mutable lastStamp = 256L
    let drawn = Array.zeroCreate<int64> 240
    let drawnColors = Array.zeroCreate<uint32> 32
    let mutable drawnTo: uint32[] = Unchecked.defaultof<uint32[]>
    let sameAs = Array.zeroCreate<int64> 240
    let mutable wipes = 1L
    let seenBanks = Array.create (4 * 4) -1
    let mutable lastBanks = 0
    let underSprites = Array.zeroCreate<int64> 240
    let spritesDrawn = Array.zeroCreate<int64> 240
    let spritesMoved = Array.zeroCreate<int64> 272
    let spritesOn = Array.zeroCreate<uint32> (240 * 8)
    let spriteCounts = Array.zeroCreate<int> 240
    let mutable spriteStamp = 1L
    let mutable lookStamp = 1L
    let mutable lookedOam: byte[] = Unchecked.defaultof<byte[]>
    let lastOam = Array.zeroCreate<byte> 256
    let mutable lookCtrl = -1
    let mutable lookChanges = 0L
    let mutable lookPages = 0L
    let lookBanks = Array.zeroCreate<int> 8

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let rowOf (v: uint16) =
        ((int v >>> 2) &&& 0xF8) ||| ((int v >>> 12) &&& 7)

    let wipeLines () =
        wipes <- wipes + 1L
        System.Array.Clear drawn
        System.Array.Clear underSprites

    let columnOf (v: uint16) =
        (int v &&& 31) ||| ((int v >>> 5) &&& 32)

    let shownFrom (column: int) =
        System.Numerics.BitOperations.RotateLeft(0x1FFFFFFFFUL, column)

    let nextOf (v: uint16) =
        let column = columnOf v + 33

        uint16 ((int v &&& ~~~0x41F) ||| (column &&& 31) ||| ((column &&& 32) <<< 5))

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let markOf (row: int) (at: int) (fineX: int) (clipped: bool) =
        (rowStamp.[row] <<< 20)
        ||| (int64 at <<< 4)
        ||| (int64 fineX <<< 1)
        ||| (if clipped then 1L else 0L)

    let keepTile (row: int) (column: int) (tile: uint64) : uint64 =
        let i = row * 96 + column
        let old = rowTiles.[i]
        rowTiles.[i] <- tile

        if column < 32 then
            rowTiles.[i + 64] <- tile

        old ^^^ tile

    let keepTiles (row: int) (first: int) (colorBit: byte[]) (pal: byte[]) : uint64 =
        let colors =
            MemoryMarshal.Cast<byte, uint64>(System.ReadOnlySpan<byte>(colorBit, 0, 264))

        let pals = MemoryMarshal.Cast<byte, uint64>(System.ReadOnlySpan<byte>(pal, 0, 264))
        let mutable changed = 0UL

        for i in 0 .. colors.Length - 1 do
            changed <- changed ||| keepTile row ((first + i) &&& 63) (colors.[i] ||| (pals.[i] <<< 2))

        changed

    let sameBytes (a: byte[]) (atA: int) (b: byte[]) (atB: int) (count: int) : bool =
        let left = System.ReadOnlySpan<byte>(a, atA, count)
        let right = System.ReadOnlySpan<byte>(b, atB, count)
        System.MemoryExtensions.SequenceEqual<byte>(left, right)

    let restamp (row: int) : unit =
        lastStamp <- lastStamp + 1L
        rowStamp.[row] <- lastStamp

    let joinRow (colorBit: byte[]) (pal: byte[]) =
        let joined = System.Span<uint64>(rowTiles, Joined * 96, 33)

        let colors =
            MemoryMarshal.Cast<byte, uint64>(System.ReadOnlySpan<byte>(colorBit, 0, 264))

        let pals = MemoryMarshal.Cast<byte, uint64>(System.ReadOnlySpan<byte>(pal, 0, 264))

        for i in 0 .. joined.Length - 1 do
            joined.[i] <- colors.[i] ||| (pals.[i] <<< 2)
#endif

    let mutable watchesLines = false
    let mutable onScanline: int -> unit = ignore

    let mutable onNametableFetch: uint16 -> unit = ignore

    let mutable suppressA12 = false

    let mutable useNtSource = false
    let ntSrc = Array.zeroCreate<int> 4
#if !FABLE_COMPILER
    let mutable ntInBanks = false

    let fitsBanks (src: int) =
        src = -1
        || src = -2
        || src >= 0 && src &&& 0x3FF = 0 && src + 0x400 <= writableFrom
#endif

    let mutable fillTile = 0uy
    let mutable fillAttr = 0uy

    let mutable exGraphics = false
    let mutable exRam: byte[] = Array.empty

    let mutable suppressDuringRender = true

    let mutable palette = Palette.nesColors
    let mutable outputPalette = Palette.nesColors
    let mutable tinted: uint32[] = Array.empty
    let tintedPalettes: uint32[][] = Array.create 16 Array.empty
    let mutable redInLowByte = false

    let mutable captureLines = false
    let mutable lineGeneration = 0
    let mutable lastCapturedLine = 239
    let lineGen = Array.create 240 -1
    let lineV = Array.zeroCreate<int> 240
    let lineBgBase = Array.zeroCreate<uint16> 240
    let lineBanks = Array.zeroCreate<int> (240 * 8)
    let lineNtSlots = Array.zeroCreate<int> (240 * 4)
    let lineExGraphics = Array.zeroCreate<bool> 240
    let lineFetchedGen = Array.create 240 -1
    let lineColorBit = Array.zeroCreate<byte> (240 * 264)
    let lineSrcPal = Array.zeroCreate<byte> (240 * 264)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let chrIndexIn (banks: int[]) (a: uint16) =
        let slot = int (a >>> 10) &&& 7
        let i = FastArray.itemUnchecked slot banks + int (a &&& 0x3FFus)
#if FABLE_COMPILER
        i % activeChr.Length
#else
        if activeChrMask >= 0 && i >= 0 then
            i &&& activeChrMask
        else
            i % activeChr.Length
#endif

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let chrIndex (a: uint16) = chrIndexIn chrBanks a

#if !FABLE_COMPILER
    let writeChr (i: int) (value: byte) =
        if chr.[i] <> value then
            chr.[i] <- value
            chrChanges <- chrChanges + 1L
            let tile = i >>> 4

            if redraws = redrawsSeen || redrawn.[int (redraws - 1L) &&& 7] <> tile then
                redrawn.[int redraws &&& 7] <- tile
                redraws <- redraws + 1L

            if chrPages.Length > 0 then
                let page = i >>> 10
                let slice = page * 8 + (i &&& 7)
                chrPages.[page] <- chrPages.[page] + 1L
                chrSlices.[slice] <- chrSlices.[slice] + 1L
#endif

    new(chrData: byte[], mirror: NametableMirror) = PpuBus(chrData, mirror, 8192, 0)

    new(chrData: byte[], mirror: NametableMirror, chrRamSize: int) = PpuBus(chrData, mirror, chrRamSize, 0)

    member _.SetChrBanks(offsets: int[]) = Array.blit offsets 0 chrBanks 0 8

    member _.ChrBanksBuffer = chrBanks

    member _.BgChrBanksBuffer = splitBanks

    member _.SplitBgChr(on: bool, forData: bool) =
        bgBanks <- if on then splitBanks else chrBanks
        dataFromBg <- on && forData

#if !FABLE_COMPILER
    member _.FillBgPalette(dst: uint32[]) =
        shownTo <- Unchecked.defaultof<uint32[]>
        memory.FillBgColors(dst, palette)

    member internal _.RefreshBgPalette(dst: uint32[], frame: uint64) : bool =
        let ram = System.ReadOnlySpan<byte>(memory.PaletteRam, 0, 32)
        let shown = System.Span<byte>(shownRam, 0, 32)

        if
            obj.ReferenceEquals(shownTo, dst)
            && obj.ReferenceEquals(shownColors, palette)
            && shownFrame = frame
            && Vector128.EqualsAll(Vector128.Create<byte>(ram), Vector128.Create<byte>(shownRam, 0))
            && Vector128.EqualsAll(Vector128.Create<byte>(ram.Slice 16), Vector128.Create<byte>(shownRam, 16))
        then
            false
        else
            memory.FillBgColors(dst, palette)
            ram.CopyTo shown
            shownTo <- dst
            shownColors <- palette
            shownFrame <- frame

            if not (System.MemoryExtensions.SequenceEqual(System.ReadOnlySpan<uint32>(dst, 0, 32), drawnColors)) then
                System.Array.Copy(dst, drawnColors, 32)
                wipeLines ()

            true

    member internal _.ShowsBgPalette(dst: uint32[]) : bool = obj.ReferenceEquals(shownTo, dst)

    member internal _.ForgetBgPalette() : unit =
        shownTo <- Unchecked.defaultof<uint32[]>

    member internal _.BgPlanes = bgPlanes

    member internal _.ForgetLine(line: int) : unit =
        drawn.[line] <- 0L
        sameAs.[line] <- 0L
        underSprites.[line] <- 0L

    member private _.CompareOam(oam: byte[]) : unit =
        spriteStamp <- spriteStamp + 1L
        let now = MemoryMarshal.Cast<byte, uint32>(System.ReadOnlySpan<byte>(oam, 0, 256))
        let last = MemoryMarshal.Cast<byte, uint32>(System.Span<byte>(lastOam, 0, 256))

        for i in 0 .. now.Length - 1 do
            if now.[i] <> last.[i] then
                System.Span<int64>(spritesMoved, int (last.[i] &&& 0xFFu) + 1, 16).Fill spriteStamp
                System.Span<int64>(spritesMoved, int (now.[i] &&& 0xFFu) + 1, 16).Fill spriteStamp
                last.[i] <- now.[i]

        lookedOam <- oam

    member private _.SpritePages(ctrl: int) : int64 =
        if ctrl &&& (int PpuState.CtrlSpriteSize <<< 8) <> 0 then
            changesIn 0 8
        elif ctrl &&& (int PpuState.CtrlSpritePattern <<< 8) <> 0 then
            changesIn 4 4
        else
            changesIn 0 4

    member private this.SpritesRewritten(ctrl: int) : bool =
        if this.SpritePages ctrl = lookPages then
            lookChanges <- chrChanges
            false
        else
            true

    member private this.KeepLook(ctrl: int) : unit =
        spriteStamp <- spriteStamp + 1L
        lookStamp <- spriteStamp
        lookCtrl <- ctrl
        lookChanges <- chrChanges
        lookPages <- this.SpritePages ctrl
        System.Array.Copy(chrBanks, lookBanks, 8)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    member private _.SpriteBanksMoved(ctrl: int) : bool =
        let tall = ctrl &&& (int PpuState.CtrlSpriteSize <<< 8) <> 0

        let first =
            if ctrl &&& (int PpuState.CtrlSpritePattern <<< 8) <> 0 then
                4
            else
                0

        if
            tall
            || not (
                Vector128.EqualsAll(Vector128.Create<int>(chrBanks, first), Vector128.Create<int>(lookBanks, first))
            )
        then
            true
        else
            System.Array.Copy(chrBanks, lookBanks, 8)
            false

    member internal this.LookSprites(state: PpuState) : unit =
        if not state.OamSeen || not (obj.ReferenceEquals(lookedOam, state.Oam)) then
            this.CompareOam state.Oam
            state.OamSeen <- true

        let ctrl =
            int (state.Ctrl &&& (PpuState.CtrlSpriteSize ||| PpuState.CtrlSpritePattern))
            <<< 8
            ||| int (state.Mask &&& (PpuState.MaskSprEnable ||| PpuState.MaskSprLeftClip))

        if
            ctrl <> lookCtrl
            || not (
                Vector128.EqualsAll(Vector128.Create<int>(chrBanks, 0), Vector128.Create<int>(lookBanks, 0))
                && Vector128.EqualsAll(Vector128.Create<int>(chrBanks, 4), Vector128.Create<int>(lookBanks, 4))
               )
               && this.SpriteBanksMoved ctrl
            || lookChanges <> chrChanges && this.SpritesRewritten ctrl
        then
            this.KeepLook ctrl

    member internal _.AreSpritesMoved(line: int) : bool =
        let stamp = spritesDrawn.[line]
        stamp >= lookStamp && stamp < spritesMoved.[line]

    member internal _.AreSpritesOn(line: int, sprites: uint64) : bool =
        let now =
            MemoryMarshal.Cast<byte, uint32>(System.ReadOnlySpan<byte>(lastOam, 0, 256))

        let kept = System.ReadOnlySpan<uint32>(spritesOn, line * 8, 8)
        let mutable left = sprites
        let mutable count = 0

        while left <> 0UL
              && count < kept.Length
              && kept.[count] = now.[System.Numerics.BitOperations.TrailingZeroCount left] do
            left <- left &&& (left - 1UL)
            count <- count + 1

        if (left = 0UL || count = kept.Length) && spriteCounts.[line] = count then
            spritesDrawn.[line] <- spriteStamp
            true
        else
            false

    member internal _.KeepPlaces(line: int, slots: SlotV[]) : unit =
        let count = ~~~spriteCounts.[line]

        if count >= 0 then
            let now =
                MemoryMarshal.Cast<byte, uint32>(System.ReadOnlySpan<byte>(lastOam, 0, 256))

            let kept = System.Span<uint32>(spritesOn, line * 8, count)

            for place in 0 .. kept.Length - 1 do
                kept.[place] <- now.[slots.[place].OamIdx]

            spriteCounts.[line] <- count

    member internal this.KeepSprites(state: PpuState, line: int, count: int) : unit =
        if skipPixels then
            this.ForgetLine line
        else
            this.LookSprites state
            spritesDrawn.[line] <- spriteStamp
            spriteCounts.[line] <- ~~~count

            if count > 0 then
                underSprites.[line] <- drawn.[line]
                drawn.[line] <- 0L
                sameAs.[line] <- 0L

    member internal _.KeepsLine(line: int, frame: uint32[], at: int, fineX: int, clipped: bool) : bool =
        if not (obj.ReferenceEquals(drawnTo, frame)) then
            drawnTo <- frame
            wipeLines ()

        sameAs.[line] <- 0L
        underSprites.[line] <- 0L
        spritesDrawn.[line] <- 0L

        if at = JoinedAt then
            drawn.[line] <- 0L
            false
        else
            let want = markOf (rowOf (uint16 at)) at fineX clipped

            if drawn.[line] = want then
                true
            else
                drawn.[line] <- want
                false

    member _.PaletteRam = memory.PaletteRam

#endif

    member _.Palette
        with get () = palette
        and set (v: uint32[]) =
            if isNull (box v) || v.Length <> 64 then
                invalidArg "value" $"システムパレットは 64 色でなければならない（実際: %d{if isNull (box v) then -1 else v.Length}）"

            palette <- v
            outputPalette <- v
            tinted <- Array.empty
            Array.fill tintedPalettes 0 16 Array.empty

    member _.RedInLowByte
        with get () = redInLowByte
        and set (v: bool) =
            redInLowByte <- v
            tinted <- Array.empty
            Array.fill tintedPalettes 0 16 Array.empty

    member internal _.DrawIndexes(on: bool) : unit =
        palette <- if on then Palette.indexes else outputPalette

    member internal _.TintedColors: uint32[] =
        if tinted.Length = 0 then
            tinted <- Palette.tinted redInLowByte outputPalette

        tinted

    member internal this.DrawTinted(mask: byte) : unit =
        let at = int (((mask >>> 5) <<< 1) ||| (mask &&& 1uy))

        if tintedPalettes.[at].Length = 0 then
            let colors = this.TintedColors
            let emphasis = int (mask >>> 5) <<< 6
            let keep = if mask &&& 1uy <> 0uy then 0x30 else 0x3F
            tintedPalettes.[at] <- Array.init 64 (fun i -> colors.[emphasis ||| (i &&& keep)])

        palette <- tintedPalettes.[at]

    member _.ChrProtected
        with get () = not (System.Object.ReferenceEquals(activeChr, chr))
        and set (v: bool) =
#if !FABLE_COMPILER
            if v = System.Object.ReferenceEquals(activeChr, chr) then
                swapChr ()
#endif
            if v then
                if protectPattern.Length = 0 then
                    protectPattern <- Array.create 8192 0x01uy

                activeChr <- protectPattern
            else
                activeChr <- chr
#if !FABLE_COMPILER
            activeChrMask <- maskOf activeChr
#endif

    member _.SetMirror(m: NametableMirror) = memory.SetMirror(m)

    member _.SetNtSources(sources: int[]) =
        Array.blit sources 0 ntSrc 0 4
        useNtSource <- true
#if !FABLE_COMPILER
        ntInBanks <-
            fitsBanks ntSrc.[0]
            && fitsBanks ntSrc.[1]
            && fitsBanks ntSrc.[2]
            && fitsBanks ntSrc.[3]

        if ntInBanks then
            memory.SetNtSources(ntSrc, chr)
#endif

    member _.ClearNtSources() =
        useNtSource <- false
#if !FABLE_COMPILER
        memory.FollowMirror()
#endif

    member _.SetFill(tile: byte, attrByte: byte) =
        fillTile <- tile
        fillAttr <- attrByte

    member _.SetExGraphics(on: bool, exram: byte[]) =
        exGraphics <- on
        exRam <- exram

    member _.ExGraphics = exGraphics

    member _.ExRamAttr(v: uint16) = exRam.[int (v &&& 0x3FFus)]

    member _.ExAttrPattern(exByte: byte, tileIdx: byte, row: int, plane: int) : byte =
        let exBank = int exByte &&& 0x3F
        let addr = (exBank <<< 12) ||| (int tileIdx <<< 4) ||| (plane <<< 3) ||| row
        chr.[addr % chr.Length]


    member _.IsChrRam = isChrRam

    member _.ChrRamSize = if isChrRam then chr.Length else 0

    member _.SnapshotChr() : byte[] =
        if writableFrom < chr.Length then
            Array.sub chr writableFrom (chr.Length - writableFrom)
        else
            [||]

    member this.SnapshotChrInto(dst: byte[]) : byte[] =
        let n = max 0 (chr.Length - writableFrom)

        if n > 0 && dst.Length = n then
            Array.blit chr writableFrom dst 0 n
            dst
        else
            this.SnapshotChr()

    member _.LoadChr(src: byte[]) =
        if writableFrom < chr.Length then
            Array.blit src 0 chr writableFrom (min src.Length (chr.Length - writableFrom))
#if !FABLE_COMPILER
            swapChr ()
#endif

    member _.SnapshotChrBanks() : int[] = Array.copy chrBanks

    member _.SnapshotVram() : byte[] = memory.SnapshotVram()

    member _.SnapshotVramInto(dst: byte[]) : byte[] = memory.SnapshotVramInto dst

    member _.SnapshotPalette() : byte[] = memory.SnapshotPalette()

    member _.Mirror = memory.Mirror

    member _.LoadVram(src: byte[]) =
#if !FABLE_COMPILER
        wipeLines ()
#endif
        memory.LoadVram(src)

    member _.LoadPalette(src: byte[]) =
#if !FABLE_COMPILER
        shownTo <- Unchecked.defaultof<uint32[]>
#endif
        memory.LoadPalette(src)

    member _.OnAddress
        with set (cb: uint16 -> unit) =
            watchesFetch <- true
#if !FABLE_COMPILER
            followsLatch <- false
#endif
            onAddress <- cb

    member _.OnScheduledAddress
        with set (cb: uint16 -> unit) =
#if !FABLE_COMPILER
            wantsScheduledA12 <- true
#endif
            onScheduledAddress <- cb

#if !FABLE_COMPILER
    member _.WantsScheduledA12 = wantsScheduledA12
#endif

    member _.OnChrFetched
        with set (cb: uint16 -> unit) =
            watchesFetch <- true
            watchesChr <- true
#if !FABLE_COMPILER
            followsLatch <- false
#endif
            onChrFetched <- cb

#if !FABLE_COMPILER
    member internal _.LatchSelection
        with set (selection: int -> int) =
            followsLatch <- true
            latchSelection <- selection

    member internal _.FollowsLatch = followsLatch
#endif

    member _.WatchesChr = watchesChr

    member _.SuppressDuringRender
        with get () = suppressDuringRender
        and set (v: bool) = suppressDuringRender <- v

    member _.SuppressA12
        with get () = suppressA12
        and set (v: bool) = suppressA12 <- v

    member _.NotifyA12(addr: uint16) = onScheduledAddress addr

    member _.OnScanline
        with set (cb: int -> unit) =
            watchesLines <- true
            onScanline <- cb

    member _.NotifyScanline(scanline: int) = onScanline scanline

    member _.OnNametableFetch
        with set (cb: uint16 -> unit) =
            watchesLines <- true
            onNametableFetch <- cb

    member _.NotifyNametableFetch(addr: uint16) = onNametableFetch addr

    member _.SkipPixels
        with get () = skipPixels
        and set (v: bool) = skipPixels <- v

    member _.CaptureLines
        with get () = captureLines
        and set (v: bool) = captureLines <- v

    member _.CaptureLine(scanline: int, v: uint16, bgBase: uint16) =
        if scanline >= 0 && scanline < 240 then
            if scanline <= lastCapturedLine then
                lineGeneration <- lineGeneration + 1

            lastCapturedLine <- scanline
            lineGen.[scanline] <- lineGeneration
            lineV.[scanline] <- int v
            lineBgBase.[scanline] <- bgBase
            Array.blit bgBanks 0 lineBanks (scanline * 8) 8

            for slot in 0..3 do
                lineNtSlots.[scanline * 4 + slot] <-
                    if useNtSource then
                        ntSrc.[slot]
                    else
                        -(memory.NtBankOf slot) - 1

            lineExGraphics.[scanline] <- exGraphics

    member _.CaptureFetched(scanline: int, colorBit: byte[], pal: byte[]) =
        if scanline >= 0 && scanline < 240 then
            lineFetchedGen.[scanline] <- lineGeneration
            Array.blit colorBit 0 lineColorBit (scanline * 264) 264
            Array.blit pal 0 lineSrcPal (scanline * 264) 264

    member _.HasFetched(scanline: int) =
        lineFetchedGen.[scanline] = lineGen.[scanline]

    member _.FetchedColorBit(scanline: int, i: int) = lineColorBit.[scanline * 264 + i]

    member _.FetchedPal(scanline: int, i: int) = lineSrcPal.[scanline * 264 + i]

    member _.CapturedNtSlot(scanline: int, slot: int) =
        lineNtSlots.[scanline * 4 + (slot &&& 3)]

    member _.CapturedExGraphics(scanline: int) = lineExGraphics.[scanline]

    member _.PeekNtCaptured(scanline: int, addr: uint16) =
        let src = lineNtSlots.[scanline * 4 + (int ((addr &&& 0xFFFus) >>> 10) &&& 3)]
        let off = int (addr &&& 0x3FFus)

        if src >= 0 then
            chr.[src + off]
        elif src = -3 then
            0uy
        elif src = -4 then
            (if off >= 0x3C0 then fillAttr else fillTile)
        else
            memory.ReadNtBank(-src - 1, off)

    member _.CapturedV(scanline: int) =
        let g = lineGen.[scanline]

        if g = lineGeneration || (g = lineGeneration - 1 && scanline > lastCapturedLine) then
            lineV.[scanline]
        else
            -1

    member _.CapturedBgBase(scanline: int) = lineBgBase.[scanline]

    member _.PeekCaptured(scanline: int, addr: uint16) =
        let a = addr &&& 0x1FFFus
        let slot = int (a >>> 10) &&& 7
        chr.[(lineBanks.[scanline * 8 + slot] + int (a &&& 0x3FFus)) % activeChr.Length]

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member _.Read(addr: uint16) =
        let a = addr &&& 0x3FFFus

        if a < 0x2000us then
            if not suppressA12 then
                onAddress a
                let b = FastArray.itemUnchecked (chrIndex a) activeChr
                onChrFetched a
                b
            else
                FastArray.itemUnchecked (chrIndex a) activeChr
        elif useNtSource && a < 0x3F00us then
            let slot = int ((a &&& 0xFFFus) >>> 10) &&& 3
            let src = ntSrc.[slot]
            let off = int (a &&& 0x3FFus)

            if src >= 0 then
                chr.[src + off]
            elif src = -3 then
                0uy
            elif src = -4 then
                (if off >= 0x3C0 then fillAttr else fillTile)
            else
                memory.ReadNtBank(-src - 1, off)
        else
            memory.Read(a)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member _.ReadBgPattern(addr: uint16) =
        let a = addr &&& 0x1FFFus

        if not suppressA12 then
            onAddress a
            let b = FastArray.itemUnchecked (chrIndexIn bgBanks a) activeChr
            onChrFetched a
            b
        else
            FastArray.itemUnchecked (chrIndexIn bgBanks a) activeChr

    member this.ReadData(addr: uint16) =
        if dataFromBg && addr &&& 0x3FFFus < 0x2000us then
            this.ReadBgPattern addr
        else
            this.Read addr

#if !FABLE_COMPILER
    member _.FastBgFetch =
        (suppressA12 || not watchesFetch && obj.ReferenceEquals(bgBanks, chrBanks))
        && (not useNtSource || ntInBanks && not watchesLines)
        && not exGraphics

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member private _.ReadBgTile(v: int) : int =
        let vram = memory.Vram
        let bank = memory.NtBanks.[(v >>> 10) &&& 3] * 0x400
        let tileIdx = int vram.[bank + (v &&& 0x3FF)]

        let attr =
            int vram.[bank + (0x3C0 ||| ((v >>> 4) &&& 0x38) ||| ((v >>> 2) &&& 0x07))]

        (tileIdx <<< 4) ||| ((attr >>> (((v >>> 4) &&& 4) ||| (v &&& 2))) &&& 3)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    member private this.FetchBgRuns
        (bgBase: int, v0: uint16, first: int, last: int, spread: uint64[], colorBit: byte[], pal: byte[])
        : uint16 =
        let sp = System.ReadOnlySpan<uint64>(spread, 0, 256)
        let chrArr = activeChr
        let mask = activeChrMask
        let banks = System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)
        let gen = uint64 (uint32 memory.NtGen) <<< 32
        let mutable v = int v0
        let row = (v >>> 12) &&& 7
        let mutable tile = first

        while tile <= last do
            let n = min (last - tile + 1) (32 - (v &&& 0x1F))
            let k = v &&& 0xFFF
            let cache = System.Span<uint64>(memory.BgTileCache, k, n)

            let cbs =
                System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(
                    System.Span<byte>(colorBit, tile * 8, n * 8)
                )

            let ps =
                System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(pal, tile * 8, n * 8))

            for i in 0 .. cache.Length - 1 do
                let mutable d = cache.[i] ^^^ gen

                if d >>> 32 <> 0UL then
                    d <- uint64 (this.ReadBgTile(v + i))
                    cache.[i] <- gen ||| d

                let t = int d

                let j = (banks.[(t >>> 10) &&& 3] &&& mask) + (t &&& 0x3F0) + row

                let bits = sp.[int chrArr.[j]] ||| (sp.[int chrArr.[j + 8]] <<< 1)
                let fill = uint64 (t &&& 3) * 0x0101010101010101UL

                if System.BitConverter.IsLittleEndian then
                    cbs.[i] <- bits
                    ps.[i] <- fill
                else
                    cbs.[i] <- System.Buffers.Binary.BinaryPrimitives.ReverseEndianness bits
                    ps.[i] <- System.Buffers.Binary.BinaryPrimitives.ReverseEndianness fill

            tile <- tile + n

            v <-
                if k &&& 0x1F = 32 - n then
                    (v &&& ~~~0x1F) ^^^ 0x400
                else
                    v + n

        uint16 v

    member private this.FetchBgLoop
        (bgBase: int, v0: uint16, first: int, last: int, sp: System.ReadOnlySpan<uint64>, colorBit: byte[], pal: byte[])
        : uint16 =
        let chrArr = activeChr
        let mask = activeChrMask
        let banks = chrBanks
        let cache = System.Span<uint64>(memory.BgTileCache, 0, 0x1000)
        let gen = uint64 (uint32 memory.NtGen) <<< 32

        let cbs =
            System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(colorBit))

        let ps =
            System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(pal))

        let mutable v = int v0
        let rowBase = bgBase ||| ((v >>> 12) &&& 7)

        for tile in first..last do
            let k = v &&& 0xFFF
            let e = cache.[k]

            let packed =
                if e &&& 0xFFFFFFFF00000000UL = gen then
                    int e
                else
                    let d = this.ReadBgTile v
                    cache.[k] <- gen ||| uint64 d
                    d

            let p = packed &&& 3
            let a = rowBase ||| (packed &&& 0xFF0)
            let i = banks.[(a >>> 10) &&& 7] + (a &&& 0x3FF)
            let mutable lo = 0uy
            let mutable hi = 0uy

            if mask >= 0 && i >= 0 then
                lo <- chrArr.[i &&& mask]
                hi <- chrArr.[(i + 8) &&& mask]
            else
                lo <- chrArr.[i % chrArr.Length]
                hi <- chrArr.[(i + 8) % chrArr.Length]

            if uint32 tile >= uint32 cbs.Length then
                raise (System.ArgumentOutOfRangeException("start"))

            let bits = sp.[int lo] ||| (sp.[int hi] <<< 1)

            cbs.[tile] <-
                if System.BitConverter.IsLittleEndian then
                    bits
                else
                    System.Buffers.Binary.BinaryPrimitives.ReverseEndianness bits

            if uint32 tile >= uint32 ps.Length then
                raise (System.ArgumentOutOfRangeException("start"))

            let fill = uint64 p * 0x0101010101010101UL

            ps.[tile] <-
                if System.BitConverter.IsLittleEndian then
                    fill
                else
                    System.Buffers.Binary.BinaryPrimitives.ReverseEndianness fill

            v <-
                if v &&& 0x1F = 0x1F then
                    (v &&& ~~~0x1F) ^^^ 0x400
                else
                    v + 1

        uint16 v

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member private _.BgBanksAligned(bgBase: int) =
        let b = System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)

        activeChrMask >= 0x3FF
        && (b.[0] ||| b.[1] ||| b.[2] ||| b.[3]) &&& 0x800003FF = 0

    member this.FetchBgTiles
        (bgBase: int, v0: uint16, first: int, last: int, spread: uint64[], colorBit: byte[], pal: byte[])
        : uint16 =
        if
            not (obj.ReferenceEquals(spread, null))
            && spread.Length >= 256
            && not (obj.ReferenceEquals(colorBit, null))
            && not (obj.ReferenceEquals(pal, null))
            && first >= 0
            && last < (colorBit.Length >>> 3)
            && last < (pal.Length >>> 3)
            && bgBase &&& ~~~0x1000 = 0
            && this.BgBanksAligned bgBase
        then
            this.FetchBgRuns(bgBase, v0, first, last, spread, colorBit, pal)
        elif obj.ReferenceEquals(spread, null) && first <= last then
            raise (System.NullReferenceException())
        else
            this.FetchBgLoop(bgBase, v0, first, last, System.ReadOnlySpan<uint64>(spread), colorBit, pal)

    member internal _.FastExFetch =
        exGraphics
        && chrMask >= 0x3FF
        && exRam.Length >= 0x400
        && (not useNtSource || ntInBanks)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    member internal _.FetchExTiles
        (v0: uint16, first: int, last: int, spread: uint64[], colorBit: byte[], pal: byte[])
        : uint16 =
        let sp = System.ReadOnlySpan<uint64>(spread, 0, 256)
        let chrArr = chr
        let mask = chrMask
        let mutable v = int v0
        let row = (v >>> 12) &&& 7
        let mutable tile = first

        while tile <= last do
            let n = min (last - tile + 1) (32 - (v &&& 0x1F))
            let k = v &&& 0x3FF
            let bank = memory.NtBanks.[(v >>> 10) &&& 3] * 0x400
            let names = System.ReadOnlySpan<byte>(memory.Vram, bank + k, n)
            let looks = System.ReadOnlySpan<byte>(exRam, k, n)

            let cbs =
                System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(
                    System.Span<byte>(colorBit, tile * 8, n * 8)
                )

            let ps =
                System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(pal, tile * 8, n * 8))

            for i in 0 .. names.Length - 1 do
                let look = int looks.[i]
                let at = (((look &&& 0x3F) <<< 12) ||| (int names.[i] <<< 4) ||| row) &&& mask
                let bits = sp.[int chrArr.[at]] ||| (sp.[int chrArr.[at + 8]] <<< 1)
                let fill = uint64 (look >>> 6) * 0x0101010101010101UL

                if System.BitConverter.IsLittleEndian then
                    cbs.[i] <- bits
                    ps.[i] <- fill
                else
                    cbs.[i] <- System.Buffers.Binary.BinaryPrimitives.ReverseEndianness bits
                    ps.[i] <- System.Buffers.Binary.BinaryPrimitives.ReverseEndianness fill

            tile <- tile + n

            v <-
                if (v &&& 0x1F) + n = 32 then
                    (v &&& ~~~0x1F) ^^^ 0x400
                else
                    v + n

        uint16 v

    member private _.IsExRowKept(row: int, v0: int) : bool =
        exRowV.[row] = v0
        && exRowChanges.[row] = chrChanges
        && (let left = 32 - (v0 &&& 0x1F)
            let k = v0 &&& 0x3FF
            let near = memory.NtBanks.[(v0 >>> 10) &&& 3] * 0x400 + k
            let far = memory.NtBanks.[((v0 >>> 10) &&& 3) ^^^ 1] * 0x400 + (k &&& ~~~0x1F)
            let kept = row * 33

            sameBytes exRowNames kept memory.Vram near left
            && sameBytes exRowLooks kept exRam k left
            && sameBytes exRowNames (kept + left) memory.Vram far (33 - left)
            && sameBytes exRowLooks (kept + left) exRam (k &&& ~~~0x1F) (33 - left))

    member private _.CopyExRow(row: int, v0: int) : unit =
        let left = 32 - (v0 &&& 0x1F)
        let k = v0 &&& 0x3FF
        let near = memory.NtBanks.[(v0 >>> 10) &&& 3] * 0x400 + k
        let far = memory.NtBanks.[((v0 >>> 10) &&& 3) ^^^ 1] * 0x400 + (k &&& ~~~0x1F)
        System.Array.Copy(memory.Vram, near, exRowNames, row * 33, left)
        System.Array.Copy(exRam, k, exRowLooks, row * 33, left)
        System.Array.Copy(memory.Vram, far, exRowNames, row * 33 + left, 33 - left)
        System.Array.Copy(exRam, k &&& ~~~0x1F, exRowLooks, row * 33 + left, 33 - left)
        exRowV.[row] <- v0
        exRowChanges.[row] <- chrChanges

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    member internal this.FetchExRow(v0: uint16, spread: uint64[], colorBit: byte[], pal: byte[]) : int =
        let row = rowOf v0
        let at = int v0 &&& 0x7FFF

        if not (this.IsExRowKept(row, at)) then
            rowNext.[row] <- this.FetchExTiles(v0, 0, 32, spread, colorBit, pal)
            this.CopyExRow(row, at)
            rowTables.[row] <- -1
            rowV.[row] <- -1

            if keepTiles row (columnOf v0) colorBit pal <> 0UL then
                restamp row

        at

    member internal _.FastLatchFetch =
        followsLatch
        && not suppressA12
        && not useNtSource
        && not exGraphics
        && obj.ReferenceEquals(bgBanks, chrBanks)

    member private _.FindTileInRow(v: int, count: int, tile: byte) : int =
        let from = memory.NtBanks.[(v >>> 10) &&& 3] * 0x400 + (v &&& 0x3FF)
        System.MemoryExtensions.IndexOf(System.ReadOnlySpan<byte>(memory.Vram, from, count), tile)

    member private this.FindTile(v0: uint16, count: int, tile: byte) : int =
        let v = int v0
        let left = min count (32 - (v &&& 0x1F))
        let at = this.FindTileInRow(v, left, tile)

        if at >= 0 || left = count then
            at
        else
            match this.FindTileInRow((v &&& ~~~0x1F) ^^^ 0x400, count - left, tile) with
            | -1 -> -1
            | at -> left + at

    member private _.FlippingTile(bgBase: int) : byte =
        byte (0xFE - (latchSelection (bgBase >>> 12) &&& 1))

    member internal this.FlipsLatch(bgBase: int, v0: uint16) : bool =
        this.FindTile(v0, 33, this.FlippingTile bgBase) >= 0

    member internal this.FetchLatchedTiles
        (bgBase: int, v0: uint16, first: int, last: int, spread: uint64[], colorBit: byte[], pal: byte[])
        : uint16 =
        let mutable v = v0
        let mutable tile = first

        while tile <= last do
            let flipping = this.FlippingTile bgBase
            let at = this.FindTile(v, last - tile + 1, flipping)
            let upTo = if at < 0 then last else tile + at
            v <- this.FetchBgTiles(bgBase, v, tile, upTo, spread, colorBit, pal)

            if at >= 0 then
                onChrFetched (uint16 (bgBase ||| (int flipping <<< 4) ||| 8))

            tile <- upTo + 1

        v

    member private _.SpreadStale(line: int, tiles: uint64) : unit =
        memory.StaleTiles.[line] <- 0UL

        for row in line * 8 .. line * 8 + 7 do
            let tables = rowTables.[row]
            let left = uint64 (uint32 (tiles >>> ((tables &&& 1) <<< 5)))
            let right = uint64 (uint32 (tiles >>> ((tables &&& 2) <<< 4)))
            rowStale.[row] <- rowStale.[row] ||| left ||| (right <<< 32)

    member private _.TablesOf(v0: uint16) : int = memory.NtTables.[(int v0 >>> 11) &&& 1]

    member private _.SeeRow(row: int, v0: uint16) : unit =
        rowV.[row] <- int v0
        rowSeen.[row] <- memory.NtChanges + chrChanges
        rowNext.[row] <- nextOf v0

    member private this.IsRowFrom(row: int, bgBase: int, v0: uint16) : bool =
        rowTables.[row] = this.TablesOf v0
        && Vector128.EqualsAll(
            Vector128.Create<int>(System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)),
            Vector128.Create<int>(System.ReadOnlySpan<int>(rowBanks, row * 4, 4))
        )
        && (rowChanges.[row] = chrChanges
            || rowPages.[row] = sliceChanges (bgBase >>> 10) (row &&& 7))

    member private _.ColumnsWith(v0: uint16, name: byte) : uint64 =
        let line = int v0 &&& 0x3E0
        let table = (int v0 >>> 10) &&& 2
        let left = memory.NtBanks.[table] * 0x400 + line
        let right = memory.NtBanks.[table + 1] * 0x400 + line
        let names = Vector256.Create<byte> name

        let columns (at: int) =
            Vector256.ExtractMostSignificantBits(
                Vector256.Equals(Vector256.Create<byte>(System.ReadOnlySpan<byte>(memory.Vram, at, 32)), names)
            )

        uint64 (columns left) ||| (uint64 (columns right) <<< 32)

    member private this.FollowChr(row: int, bgBase: int, v0: uint16) : unit =
        let first = bgBase >>> 10

        if
            rowTables.[row] = this.TablesOf v0
            && Vector128.EqualsAll(
                Vector128.Create<int>(System.ReadOnlySpan<int>(chrBanks, first, 4)),
                Vector128.Create<int>(System.ReadOnlySpan<int>(rowBanks, row * 4, 4))
            )
        then
            let now = sliceChanges first (row &&& 7)
            let since = rowRedraws.[row]

            if rowPages.[row] <> now && now >= 0L && redraws - since <= int64 redrawn.Length then
                for n in since .. redraws - 1L do
                    let tile = redrawn.[int n &&& 7]

                    for slot in 0..3 do
                        if (chrBanks.[first + slot] >>> 10) % chrPages.Length = (tile >>> 6) then
                            rowStale.[row] <-
                                rowStale.[row] ||| this.ColumnsWith(v0, byte ((slot <<< 6) ||| (tile &&& 0x3F)))

                rowPages.[row] <- now

            if rowPages.[row] = now then
                rowChanges.[row] <- chrChanges
                rowRedraws.[row] <- redraws
                redrawsSeen <- redraws

    member private this.SlotsShown(row: int, v0: uint16) : int =
        if rowSlotsAt.[row] <> int v0 then
            let gen = uint64 (uint32 memory.NtGen) <<< 32
            let mutable v = int v0
            let mutable slots = 0

            for _ in 0..32 do
                let e = memory.BgTileCache.[v &&& 0xFFF] ^^^ gen
                let tile = if e >>> 32 = 0UL then int e else this.ReadBgTile v
                slots <- slots ||| (1 <<< ((tile >>> 10) &&& 3))

                v <-
                    if v &&& 0x1F = 0x1F then
                        (v &&& ~~~0x1F) ^^^ 0x400
                    else
                        v + 1

            rowSlots.[row] <- slots
            rowSlotsAt.[row] <- int v0

        rowSlots.[row]

    member private this.OnlyUnusedBanksMoved(row: int, bgBase: int, v0: uint16) : bool =
        rowTables.[row] = this.TablesOf v0
        && rowChanges.[row] = chrChanges
        && (let same =
                Vector128.Equals(
                    Vector128.Create<int>(System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)),
                    Vector128.Create<int>(System.ReadOnlySpan<int>(rowBanks, row * 4, 4))
                )

            int (Vector128.ExtractMostSignificantBits same)
            ||| ~~~(this.SlotsShown(row, v0)) = -1)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
    member private this.IsRowStillSame(row: int, bgBase: int, v0: uint16) : bool =
        let stale = memory.StaleTiles.[row >>> 3]

        if stale <> 0UL then
            this.SpreadStale(row >>> 3, stale)

        if rowChanges.[row] <> chrChanges then
            this.FollowChr(row, bgBase, v0)

        if
            rowStale.[row] &&& shownFrom (columnOf v0) = 0UL
            && (this.IsRowFrom(row, bgBase, v0) || this.OnlyUnusedBanksMoved(row, bgBase, v0))
        then
            this.SeeRow(row, v0)
            true
        else
            false

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member private this.IsRowKept(row: int, bgBase: int, v0: uint16) : bool =
        rowV.[row] = int v0
        && rowSeen.[row] = memory.NtChanges + chrChanges
        && Vector128.EqualsAll(
            Vector128.Create<int>(System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)),
            Vector128.Create<int>(System.ReadOnlySpan<int>(rowBanks, row * 4, 4))
        )
        || this.IsRowStillSame(row, bgBase, v0)

    member private this.KeepRow
        (row: int, bgBase: int, v0: uint16, spread: uint64[], colorBit: byte[], pal: byte[])
        : unit =
        if not (this.IsRowFrom(row, bgBase, v0)) then
            rowTables.[row] <- this.TablesOf v0
            rowChanges.[row] <- chrChanges
            rowRedraws.[row] <- redraws
            redrawsSeen <- redraws
            rowPages.[row] <- sliceChanges (bgBase >>> 10) (row &&& 7)
            System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4).CopyTo(System.Span<int>(rowBanks, row * 4, 4))
            rowStale.[row] <- System.UInt64.MaxValue

        rowSlotsAt.[row] <- -1
        exRowV.[row] <- -1
        let first = columnOf v0
        let shown = shownFrom first
        let mutable stale = rowStale.[row] &&& shown
        let mutable changed = 0UL
        rowStale.[row] <- rowStale.[row] &&& ~~~shown

        if System.Numerics.BitOperations.PopCount stale > FewTiles then
            this.FetchBgTiles(bgBase, v0, 0, 32, spread, colorBit, pal) |> ignore
            changed <- keepTiles row first colorBit pal
        else
            while stale <> 0UL do
                let column = System.Numerics.BitOperations.TrailingZeroCount stale
                stale <- stale &&& (stale - 1UL)

                let v = (int v0 &&& ~~~0x41F) ||| (column &&& 31) ||| ((column &&& 32) <<< 5)

                this.FetchBgTiles(bgBase, uint16 v, 0, 0, spread, colorBit, pal) |> ignore

                changed <-
                    changed
                    ||| keepTile
                            row
                            column
                            (System.BitConverter.ToUInt64(colorBit, 0)
                             ||| (System.BitConverter.ToUInt64(pal, 0) <<< 2))

        this.SeeRow(row, v0)

        if changed <> 0UL then
            restamp row

    member internal this.FetchBgRow(bgBase: int, v0: uint16, spread: uint64[], colorBit: byte[], pal: byte[]) : int =
        let row = rowOf v0

        if not (this.IsRowKept(row, bgBase, v0)) then
            this.KeepRow(row, bgBase, v0, spread, colorBit, pal)

        int v0 &&& 0x7FFF

    member internal _.CanSkipLines(frame: uint32[]) =
        obj.ReferenceEquals(drawnTo, frame)
        && (suppressDuringRender || followsLatch)
        && not watchesLines
        && not captureLines
        && not skipPixels
        && (not useNtSource || ntInBanks)
        && not exGraphics

    member private _.BanksSeen(banks: Vector128<int>) : int =
        let mutable left = 4

        while left > 0
              && not (Vector128.EqualsAll(banks, Vector128.Create<int>(seenBanks, lastBanks * 4))) do
            lastBanks <- (lastBanks + 1) &&& 3
            left <- left - 1

        if left = 0 then
            lastBanks <- (lastBanks + 1) &&& 3
            banks.CopyTo(seenBanks, lastBanks * 4)
            wipes <- wipes + 1L

        lastBanks

    member private this.LinesSeenWith(banks: Vector128<int>, fineX: int, clipped: bool) : int64 =
        let banks = this.BanksSeen banks

        ((memory.NtChanges + chrChanges + wipes) <<< 21)
        ||| (int64 banks <<< 19)
        ||| (int64 fineX <<< 1)
        ||| (if clipped then 1L else 0L)

    member internal this.LinesSeen(bgBase: int, fineX: int, clipped: bool) : int64 =
        this.LinesSeenWith(Vector128.Create<int>(System.ReadOnlySpan<int>(chrBanks, bgBase >>> 10, 4)), fineX, clipped)

    member internal this.LatchedLinesSeen(bgBase: int, fineX: int, clipped: bool) : int64 =
        let slot = bgBase >>> 10

        this.LinesSeenWith(
            Vector128.Create(latchSelection (bgBase >>> 12) ||| 0x40000000, chrBanks.[slot], chrBanks.[slot + 1], 0),
            fineX,
            clipped
        )

    member internal _.KeepLatch(line: int, bgBase: int) : unit =
        latchAfter.[line] <- latchSelection (bgBase >>> 12) &&& 1

    member internal _.LeaveLatch(line: int, bgBase: int) : bool =
        let after = latchAfter.[line]

        if latchSelection (bgBase >>> 12) &&& 1 = after then
            false
        else
            onChrFetched (uint16 (bgBase ||| ((0xFD + after) <<< 4) ||| 8))
            true

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member internal _.IsLineSame(line: int, seen: int64) : bool = sameAs.[line] = seen

    member internal _.SeeLine(line: int, seen: int64) : unit = sameAs.[line] <- seen

    member internal this.SameRow(line: int, bgBase: int, v0: uint16, fineX: int, clipped: bool) : int =
        let row = rowOf v0
        let at = int v0 &&& 0x7FFF

        if drawn.[line] = markOf row at fineX clipped && this.IsRowKept(row, bgBase, v0) then
            at
        else
            -1

    member internal this.SameSpriteRow(line: int, bgBase: int, v0: uint16, fineX: int, clipped: bool) : int =
        let stamp = spritesDrawn.[line]

        if stamp < lookStamp || stamp < spritesMoved.[line] then
            -1
        else
            let row = rowOf v0
            let at = int v0 &&& 0x7FFF
            let mark = markOf row at fineX clipped

            if
                (underSprites.[line] = mark || drawn.[line] = mark)
                && this.IsRowKept(row, bgBase, v0)
            then
                at
            else
                -1

    member internal _.JoinBgRow(next: uint16, colorBit: byte[], pal: byte[]) : int =
        rowNext.[Joined] <- next
        joinRow colorBit pal
        JoinedAt

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member internal _.BgRowNext(at: int) =
        rowNext.[if at = JoinedAt then Joined else rowOf (uint16 at)]

    member private _.TilesAt(at: int) : int =
        if at = JoinedAt then
            Joined * 96
        else
            rowOf (uint16 at) * 96 + columnOf (uint16 at)

    member internal this.BgRowPixels(at: int, fineX: int) =
        MemoryMarshal.AsBytes(System.ReadOnlySpan<uint64>(rowTiles, this.TilesAt at, 33)).Slice(fineX, 256)

    member internal this.FetchBgLine
        (bgBase: int, v0: uint16, spread: uint64[], colorBit: byte[], pal: byte[])
        : uint16 =
        let at = this.FetchBgRow(bgBase, v0, spread, colorBit, pal)

        let kept = System.ReadOnlySpan<uint64>(rowTiles, this.TilesAt at, 33)

        let colors = MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(colorBit, 0, 264))
        let pals = MemoryMarshal.Cast<byte, uint64>(System.Span<byte>(pal, 0, 264))

        for i in 0 .. kept.Length - 1 do
            colors.[i] <- kept.[i] &&& 0x0303030303030303UL
            pals.[i] <- (kept.[i] >>> 2) &&& 0x0303030303030303UL

        this.BgRowNext at

#endif
    member _.Peek(addr: uint16) =
        let a = addr &&& 0x3FFFus

        if a < 0x2000us then
            chr.[chrIndex a]
        elif useNtSource && a < 0x3F00us then
            let slot = int ((a &&& 0xFFFus) >>> 10) &&& 3
            let src = ntSrc.[slot]
            let off = int (a &&& 0x3FFus)

            if src >= 0 then
                chr.[src + off]
            elif src = -3 then
                0uy
            elif src = -4 then
                (if off >= 0x3C0 then fillAttr else fillTile)
            else
                memory.ReadNtBank(-src - 1, off)
        else
            memory.Read(a)

    member this.PeekBg(addr: uint16) =
        let a = addr &&& 0x3FFFus

        if a < 0x2000us then
            chr.[chrIndexIn bgBanks a]
        else
            this.Peek a

    member _.Write(addr: uint16, value: byte) =
        let a = addr &&& 0x3FFFus

        if a < 0x2000us then
            if not suppressA12 then
                onAddress a

            let i = chrIndexIn (if dataFromBg then bgBanks else chrBanks) a

            if i >= writableFrom then
#if FABLE_COMPILER
                chr.[i] <- value
#else
                writeChr i value
#endif
        elif useNtSource && a < 0x3F00us then
            let slot = int ((a &&& 0xFFFus) >>> 10) &&& 3
            let src = ntSrc.[slot]

            if src = -1 || src = -2 then
                memory.WriteNtBank(-src - 1, int (a &&& 0x3FFus), value)
            elif src >= ntWritableFrom then
#if FABLE_COMPILER
                chr.[src + int (a &&& 0x3FFus)] <- value
#else
                writeChr (src + int (a &&& 0x3FFus)) value
#endif
        else
            memory.Write(a, value)
