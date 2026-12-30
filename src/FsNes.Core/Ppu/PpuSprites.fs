namespace FsNes.Core.Ppu

#if !FABLE_COMPILER
open System.Runtime.Intrinsics
#endif
open FsNes.Core

module PpuSprites =

    [<Literal>]
    let private ClaimGen = 256

    [<Literal>]
    let internal OamY = 0

    [<Literal>]
    let internal OamTile = 1

    [<Literal>]
    let internal OamAttr = 2

    [<Literal>]
    let internal OamX = 3

    [<Literal>]
    let AttrPalette = 0x03uy

    [<Literal>]
    let AttrPriority = 0x20uy

    [<Literal>]
    let AttrFlipH = 0x40uy

    [<Literal>]
    let AttrFlipV = 0x80uy

    let private is8x16 (ctrl: byte) = ctrl &&& PpuState.CtrlSpriteSize <> 0uy

    let spriteHeight (ctrl: byte) = if is8x16 ctrl then 16 else 8

    let private reverseBits (b: byte) : byte =
        let mutable x = b
        x <- ((x &&& 0xF0uy) >>> 4) ||| ((x &&& 0x0Fuy) <<< 4)
        x <- ((x &&& 0xCCuy) >>> 2) ||| ((x &&& 0x33uy) <<< 2)
        x <- ((x &&& 0xAAuy) >>> 1) ||| ((x &&& 0x55uy) <<< 1)
        x

    let spritePatternAddr (ctrl: byte) (tile: byte) (row: int) (plane: int) : uint16 =
        if is8x16 ctrl then
            let tableBase = if tile &&& 0x01uy <> 0uy then 0x1000us else 0x0000us
            let topTile = tile &&& 0xFEuy

            if row < 8 then
                tableBase ||| (uint16 topTile <<< 4) ||| uint16 (row + plane * 8)
            else
                tableBase ||| (uint16 (topTile + 1uy) <<< 4) ||| uint16 (row - 8 + plane * 8)
        else
            let tableBase =
                if ctrl &&& PpuState.CtrlSpritePattern <> 0uy then
                    0x1000us
                else
                    0x0000us

            tableBase ||| (uint16 tile <<< 4) ||| uint16 (row + plane * 8)

    type SpriteSlot =
        { X: int
          Lo: byte
          Hi: byte
          Palette: byte
          BehindBg: bool
          OamIdx: int }

#if FABLE_COMPILER
    type private S = SpriteSlot
#else
    type private S = SlotV

    let private noRecords: SpriteSlot[] = [||]
#endif

    let private noSlots: S[] = [||]

#if !FABLE_COMPILER
    let inline private lowestSetBit (x: int) : int =
        System.Numerics.BitOperations.TrailingZeroCount x
#else
    let inline private lowestSetBit (x: int) : int =
        let mutable v = x
        let mutable n = 0

        if v &&& 0x0000FFFF = 0 then
            n <- n + 16
            v <- v >>> 16

        if v &&& 0x000000FF = 0 then
            n <- n + 8
            v <- v >>> 8

        if v &&& 0x0000000F = 0 then
            n <- n + 4
            v <- v >>> 4

        if v &&& 0x00000003 = 0 then
            n <- n + 2
            v <- v >>> 2

        if v &&& 0x00000001 = 0 then n + 1 else n
#endif

    [<Literal>]
    let private Crowd = 8uy

#if !FABLE_COMPILER
    let inline private bitCount (x: int) : int =
        System.Numerics.BitOperations.PopCount(uint32 x)
#else
    let private bitCount (x: int) : int =
        let mutable v = x
        let mutable n = 0

        while v <> 0 do
            v <- v &&& (v - 1)
            n <- n + 1

        n
#endif

    let private countNearby (lo: int[]) (hi: int[]) (nearby: byte[]) : bool =
        let mutable inWindow = 0
        let mutable any = false

        for y in 0 .. lo.Length - 1 do
            inWindow <- inWindow + bitCount lo.[y] + bitCount hi.[y]

            if y >= 16 then
                inWindow <- inWindow - bitCount lo.[y - 16] - bitCount hi.[y - 16]

            FsNes.Core.FastArray.setUnchecked y (byte inWindow) nearby
            any <- any || inWindow >= int Crowd

        any

    let private rebuildOamIndex (state: PpuState) : unit =
        let lo = state.OamIndexLo
        let hi = state.OamIndexHi
        let visible = lo.Length
        Array.fill lo 0 visible 0
        Array.fill hi 0 visible 0
        let oam = state.Oam

        for i in 0..63 do
            let sprY = int oam.[i * 4 + OamY] + 1

            if sprY >= 0 && sprY < visible then
                if i < 32 then
                    lo.[sprY] <- lo.[sprY] ||| (1 <<< i)
                else
                    hi.[sprY] <- hi.[sprY] ||| (1 <<< (i - 32))

        state.OamCrowded <- countNearby lo hi state.OamNearby
        state.OamIndexFor <- oam

    let private ensureOamIndex (state: PpuState) : unit =
        if not (System.Object.ReferenceEquals(state.OamIndexFor, state.Oam)) then
            rebuildOamIndex state

    [<Literal>]
    let private EvalStart = 65

    [<Literal>]
    let private OverflowDelay = 1

    let private overflowDot (oam: byte[]) (scanline: int) (height: int) : int =
        let mutable n = 0
        let mutable found = 0
        let mutable dot = EvalStart

        while n < 64 && found < 8 do
            let row = scanline - int oam.[n * 4 + OamY]

            if row >= 0 && row < height then
                found <- found + 1
                dot <- dot + 8
            else
                dot <- dot + 2

            n <- n + 1

        let mutable m = 0
        let mutable at = System.Int32.MaxValue

        while n < 64 do
            let row = scanline - int oam.[n * 4 + m]

            if row >= 0 && row < height then
                at <- dot + OverflowDelay
                n <- 64
            else
                m <- (m + 1) &&& 3
                n <- n + 1
                dot <- dot + 2

        at

    [<Literal>]
    let private Slots = 8

    [<Literal>]
    let private HeldX = 0

    [<Literal>]
    let private HeldLo = 8

    [<Literal>]
    let private HeldHi = 16

    [<Literal>]
    let private HeldInfo = 24

    [<Literal>]
    let private HeldInUse = PpuState.HeldInUse

    [<Literal>]
    let private HeldStopped = 33

    [<Literal>]
    let private HeldLine = 34

    [<Literal>]
    let private HeldFrame = 35

    [<Literal>]
    let private HeldPainted = 36

    [<Literal>]
    let private HeldCount = 37

    [<Literal>]
    let private HeldZero = 38

    [<Literal>]
    let private HeldPicked = 39

    [<Literal>]
    let private HeldNext = 71

    [<Literal>]
    let private HeldStart = 72

    [<Literal>]
    let private HeldStarted = PpuState.HeldStarted

    [<Literal>]
    let private HeldAddr = 74

    [<Literal>]
    let private HeldAddrLine = 75

    [<Literal>]
    let private HeldAddrFrom = 76

    [<Literal>]
    let private HeldSmear = 77

    [<Literal>]
    let private Frozen = 32

    [<Literal>]
    let private WantBus = -1

    [<Literal>]
    let private WantOverflow = -2

    [<Literal>]
    let private WantPicked = -3

    [<Literal>]
    let private WantAddr = -4

    let private evalAt (state: PpuState) (line: int) (start: int) (dot: int) (want: int) : byte =
        let height = spriteHeight state.Ctrl
        let oam = state.Oam
        let last = min dot 256
        let mutable addr = start
        let mutable slot = 0
        let mutable part = 0
        let mutable full = false
        let mutable ended = false
        let mutable first = 0xFFuy
        let mutable here = 0xFFuy
        let mutable picked = 0xFFuy
        let mutable seen = 0xFFuy
        let mutable overflowed = 0uy
        let mutable at = EvalStart

        if want = WantPicked then
            FastArray.fillBytes state.SprHeld HeldPicked (Slots * 4) 0xFFuy
            state.SprHeld.[HeldCount] <- byte Slots
            state.SprHeld.[HeldZero] <- 0uy

        while at <= last do
            let value = oam.[addr]
            let row = line - int value
            let inRange = row >= 0 && row < height

            if not full && not ended then
                here <- value

                if slot = 0 then
                    first <- value

                if slot = want then
                    picked <- value

                if want = WantPicked then
                    state.SprHeld.[HeldPicked + slot] <- value

                    if at = EvalStart && inRange then
                        state.SprHeld.[HeldZero] <- 1uy
            elif full && not ended && part = 0 && inRange && at + OverflowDelay <= last then
                overflowed <- 1uy

            seen <- if at = last then value else here

            let next =
                if ended || part = 4 then
                    (addr + 4) &&& 0x1FC
                elif part = 0 && not inRange then
                    if full then
                        ((addr + 4) &&& 0x1FC) ||| ((addr + 1) &&& 3)
                    else
                        (addr + 4) &&& 0x1FC
                elif part = 3 && not inRange then
                    (addr + 1) &&& 0x1FC
                else
                    addr + 1

            if not ended && part < 4 && (part > 0 || inRange) then
                part <-
                    if part < 3 then part + 1
                    elif full then 4
                    else 0

                if not full then
                    slot <- slot + 1
                    here <- 0xFFuy

                if slot = Slots * 4 then
                    slot <- 0
                    here <- first
                    full <- true

            if next > 255 then
                ended <- true

            addr <- next &&& 0xFF
            at <- at + 2

        if want >= 0 then
            picked
        elif want = WantOverflow then
            overflowed
        elif want = WantAddr then
            byte (if full then Frozen else slot)
        else
            seen

    let private picksFromStart (state: PpuState) : bool =
        PpuState.maskAt state (EvalStart + PpuState.LayerDelay)
        &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable)
        <> 0uy

    let private findStart (state: PpuState) (line: int) : int =
        if int state.SprHeld.[HeldStarted] = line + 1 then
            int state.SprHeld.[HeldStart]
        elif line = state.Scanline && state.Cycle <= 256 && picksFromStart state then
            int state.OamAddr
        else
            0

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private startOf (state: PpuState) (line: int) : int =
        if state.OamAddr = 0uy && state.SprHeld.[HeldStarted] = 0uy then
            0
        else
            findStart state line

    let keepStart (state: PpuState) : unit =
        if
            int state.SprHeld.[HeldStarted] <> state.Scanline + 1
            && state.Scanline < PpuState.VBlankScanline - 1
            && state.Cycle >= EvalStart
            && state.Cycle <= 256
            && picksFromStart state
        then
            state.SprHeld.[HeldStart] <- state.OamAddr
            state.SprHeld.[HeldStarted] <- byte (state.Scanline + 1)

    let forgetStart (state: PpuState) : unit =
        state.SprHeld.[HeldStarted] <- 0uy
        state.SprHeld.[HeldAddrLine] <- 0uy

    let settleOverflow (state: PpuState) : unit =
        if
            state.Status &&& PpuState.SpriteOverflow = 0uy
            && state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy
            && state.Scanline < PpuState.VBlankScanline - 1
            && state.Cycle > EvalStart
        then
            ensureOamIndex state
            let start = startOf state state.Scanline

            if start <> 0 then
                if evalAt state state.Scanline start state.Cycle WantOverflow <> 0uy then
                    state.Status <- state.Status ||| PpuState.SpriteOverflow
            elif
                state.OamCrowded
                && FsNes.Core.FastArray.itemUnchecked (state.Scanline + 1) state.OamNearby >= Crowd
                && overflowDot state.Oam state.Scanline (spriteHeight state.Ctrl) <= state.Cycle
            then
                state.Status <- state.Status ||| PpuState.SpriteOverflow

#if !FABLE_COMPILER
    let private firstOverflowLine (state: PpuState) (from: int) (until: int) : int =
        let lo = state.OamIndexLo
        let hi = state.OamIndexHi
        let height = spriteHeight state.Ctrl
        let mutable line = from
        let mutable inRange = 0

        for y in max 0 (from + 2 - height) .. from do
            inRange <- inRange + bitCount lo.[y] + bitCount hi.[y]

        let mutable searching = true

        while searching && line < until do
            inRange <- inRange + bitCount lo.[line + 1] + bitCount hi.[line + 1]

            if
                inRange >= int Crowd
                && overflowDot state.Oam line height <> System.Int32.MaxValue
            then
                searching <- false
            else
                let leaving = line + 2 - height

                if leaving >= 0 then
                    inRange <- inRange - bitCount lo.[leaving] - bitCount hi.[leaving]

                line <- line + 1

        line

    let overflowQuietLine (state: PpuState) (until: int) : int =
        if
            state.Status &&& PpuState.SpriteOverflow <> 0uy
            || state.Mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) = 0uy
        then
            System.Int32.MaxValue
        elif state.OamAddr <> 0uy || state.SprHeld.[HeldStarted] <> 0uy then
            state.Scanline
        else
            ensureOamIndex state

            if state.OamCrowded then
                let mutable line = max 0 state.Scanline

                while line < until
                      && FsNes.Core.FastArray.itemUnchecked (line + 1) state.OamNearby < Crowd do
                    line <- line + 1

                line <- firstOverflowLine state line until

                if line < until then line else System.Int32.MaxValue
            else
                System.Int32.MaxValue

#endif
#if FABLE_COMPILER
    let evaluateSprites (state: PpuState) (bus: PpuBus) (scanline: int) : PpuState * S[] =
#else
    let internal evaluateSpritesV (state: PpuState) (bus: PpuBus) (scanline: int) : int =
#endif
        let ctrl = state.Ctrl
        let height = spriteHeight ctrl
        let oam = state.Oam

        ensureOamIndex state

        let lowY =
            if scanline - height + 1 < 0 then
                0
            else
                scanline - height + 1

        let idxLo = state.OamIndexLo
        let idxHi = state.OamIndexHi
        let mutable maskLo = 0
        let mutable maskHi = 0

        if FsNes.Core.FastArray.itemUnchecked scanline state.OamNearby <> 0uy then
            for y in lowY..scanline do
                maskLo <- maskLo ||| FsNes.Core.FastArray.itemUnchecked y idxLo
                maskHi <- maskHi ||| FsNes.Core.FastArray.itemUnchecked y idxHi

        if maskLo = 0 && maskHi = 0 then
#if FABLE_COMPILER
            (state, noSlots)
#else
            0
#endif
        else

            let mutable candidates = 0
            let mutable cLo = maskLo
            let mutable cHi = maskHi

            while (cLo <> 0 || cHi <> 0) && candidates < 8 do
                if cLo <> 0 then
                    cLo <- cLo &&& (cLo - 1)
                else
                    cHi <- cHi &&& (cHi - 1)

                candidates <- candidates + 1

            let n = candidates
#if FABLE_COMPILER
            let slots = Array.zeroCreate<S> n
#else
            let slots = state.SpriteSlots
#endif
            let mutable mLo = maskLo
            let mutable mHi = maskHi

            for count in 0 .. n - 1 do
                let i =
                    if mLo <> 0 then
                        let b = lowestSetBit mLo
                        mLo <- mLo &&& (mLo - 1)
                        b
                    else
                        let b = lowestSetBit mHi
                        mHi <- mHi &&& (mHi - 1)
                        b + 32

                let o = i * 4
                let row = scanline - (int (FsNes.Core.FastArray.itemUnchecked (o + OamY) oam) + 1)
                let tile = FsNes.Core.FastArray.itemUnchecked (o + OamTile) oam
                let attrs = FsNes.Core.FastArray.itemUnchecked (o + OamAttr) oam
                let x = int (FsNes.Core.FastArray.itemUnchecked (o + OamX) oam)
                let tileRow = if attrs &&& AttrFlipV <> 0uy then height - 1 - row else row
                let lo = bus.Read(spritePatternAddr ctrl tile tileRow 0)
                let hi = bus.Read(spritePatternAddr ctrl tile tileRow 1)
                let lo' = if attrs &&& AttrFlipH <> 0uy then reverseBits lo else lo
                let hi' = if attrs &&& AttrFlipH <> 0uy then reverseBits hi else hi

                FsNes.Core.FastArray.setUnchecked
                    count
                    ({ X = x
                       Lo = lo'
                       Hi = hi'
                       Palette = attrs &&& AttrPalette
                       BehindBg = attrs &&& AttrPriority <> 0uy
                       OamIdx = i }
                    : S)
                    slots

#if FABLE_COMPILER
            (state, slots)
#else
            n
#endif

#if !FABLE_COMPILER
    let private anyOf (bits: Vector128<int>) : uint64 =
        let halves = bits.AsUInt64()
        let both = halves.ToScalar() ||| halves.GetElement 1
        (both ||| (both >>> 32)) &&& 0xFFFFFFFFUL

    let areSpritesSame (state: PpuState) (bus: PpuBus) (line: int) : bool =
        ensureOamIndex state
        let height = spriteHeight state.Ctrl
        let top = line - height + 1

        if top < 0 then
            false
        else
            let lo = System.ReadOnlySpan<int>(state.OamIndexLo, top, height)
            let hi = System.ReadOnlySpan<int>(state.OamIndexHi, top, height)
            let mutable los = Vector128<int>.Zero
            let mutable his = Vector128<int>.Zero

            for i in 0..4 .. height - 1 do
                los <- los ||| Vector128.Create<int>(lo.Slice(i, 4))
                his <- his ||| Vector128.Create<int>(hi.Slice(i, 4))

            bus.AreSpritesOn(line, anyOf los ||| (anyOf his <<< 32))

#endif
    let private Layers = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable

    [<Literal>]
    let private InfoBehind = 0x04uy

    [<Literal>]
    let private InfoZero = 0x08uy

    [<Literal>]
    let private InfoReady = 0x10uy

    [<Literal>]
    let private FetchStart = 257

    [<Literal>]
    let private CountStart = 339

    let private pickFor (state: PpuState) (line: int) (height: int) : unit =
        let held = state.SprHeld
        let oam = state.Oam
        let mutable count = 0
        let mutable n = 0
        held.[HeldZero] <- 0uy

        while line >= 0 && line < PpuState.VBlankScanline - 1 && n < 64 && count < Slots do
            let row = line - int oam.[n * 4 + OamY]

            if row >= 0 && row < height then
                for k in 0..3 do
                    held.[HeldPicked + count * 4 + k] <- oam.[n * 4 + k]

                if n = 0 then
                    held.[HeldZero] <- 1uy

                count <- count + 1

            n <- n + 1

        held.[HeldCount] <- byte count

    let private fetchPicked
        (state: PpuState)
        (bus: PpuBus)
        (line: int)
        (ctrl: byte)
        (first: int)
        (last: int)
        (shifted: int)
        : unit =
        let held = state.SprHeld
        let height = spriteHeight ctrl
        let suppressed = bus.SuppressA12
        bus.SuppressA12 <- true

        for i in first..last do
            let at = HeldPicked + i * 4
            let row = line - int held.[at + OamY]
            held.[HeldX + i] <- 0uy
            held.[HeldLo + i] <- 0uy
            held.[HeldHi + i] <- 0uy
            held.[HeldInfo + i] <- InfoReady

            if i < int held.[HeldCount] && row >= 0 && row < height then
                let attrs = held.[at + OamAttr]
                let x = int held.[at + OamX]
                let tileRow = if attrs &&& AttrFlipV <> 0uy then height - 1 - row else row
                let lo = bus.Read(spritePatternAddr ctrl held.[at + OamTile] tileRow 0)
                let hi = bus.Read(spritePatternAddr ctrl held.[at + OamTile] tileRow 1)
                let lo = if attrs &&& AttrFlipH <> 0uy then reverseBits lo else lo
                let hi = if attrs &&& AttrFlipH <> 0uy then reverseBits hi else hi
                let drawn = min 8 (max 0 (shifted - x))
                held.[HeldX + i] <- if x < shifted then 0uy else byte x
                held.[HeldLo + i] <- byte ((int lo <<< drawn) &&& 0xFF)
                held.[HeldHi + i] <- byte ((int hi <<< drawn) &&& 0xFF)

                held.[HeldInfo + i] <-
                    (attrs &&& AttrPalette)
                    ||| (if attrs &&& AttrPriority <> 0uy then InfoBehind else 0uy)
                    ||| (if i = 0 && held.[HeldZero] <> 0uy then InfoZero else 0uy)
                    ||| (if x < shifted then InfoReady else 0uy)

        bus.SuppressA12 <- suppressed

    let private fetchSteps (dot: int) : int =
        let n = min (Slots * 8) (max 0 (dot - FetchStart))
        n / 8 * 4 + min 3 (n % 8)

    let resumedPastPicking (state: PpuState) (line: int) : bool =
        int state.SprHeld.[HeldAddrLine] = line + 1
        && state.SprHeld.[HeldAddrFrom] <> 0uy

    let private pickedAddrAt (state: PpuState) (dot: int) : int =
        let held = state.SprHeld

        if dot > CountStart then
            0
        elif dot >= FetchStart - 1 then
            if not (resumedPastPicking state state.Scanline) then
                let at = fetchSteps dot
                if at >= Frozen then Frozen else at
            elif held.[HeldAddr] = byte Frozen then
                Frozen
            else
                let from = FetchStart - 2 + int held.[HeldAddrFrom]
                min Frozen (max 0 (int held.[HeldAddr] + fetchSteps dot - fetchSteps from))
        elif dot >= EvalStart - 1 then
            int (evalAt state state.Scanline (startOf state state.Scanline) (dot - 2) WantAddr)
        else
            dot / 2

    let private fetchesLine (state: PpuState) : bool =
        state.Scanline < PpuState.VBlankScanline - 1
        || state.Scanline = PpuState.PreRenderScanline

    let smearOam (state: PpuState) : unit =
        let row = int state.SprHeld.[HeldSmear]

        if row <> 0 then
            state.SprHeld.[HeldSmear] <- 0uy
            Array.blit state.Oam 0 state.Oam ((row &&& 31) * 8) 8
            state.OamIndexFor <- Unchecked.defaultof<byte[]>
#if !FABLE_COMPILER
            state.OamSeen <- false
#endif

    let private keepSmear (state: PpuState) (dot: int) : unit =
        if fetchesLine state then
            smearOam state

            let addr =
                if state.Scanline = PpuState.PreRenderScanline then
                    if dot > CountStart || (dot >= EvalStart - 1 && dot < FetchStart - 1) then
                        0
                    elif dot < EvalStart - 1 then
                        dot / 2
                    else
                        fetchSteps dot
                else
                    pickedAddrAt state dot

            let row =
                if dot >= EvalStart - 1 && dot < FetchStart - 1 then
                    (addr + 3) &&& ~~~3
                else
                    addr

            state.SprHeld.[HeldSmear] <- byte (row % Frozen)

    let private stopAddr (state: PpuState) (dot: int) : unit =
        state.SprHeld.[HeldAddr] <-
            if state.Scanline < PpuState.VBlankScanline - 1 then
                byte (pickedAddrAt state dot)
            else
                0uy

        state.SprHeld.[HeldAddrLine] <- 0uy

    let private resumeAddr (state: PpuState) (dot: int) : unit =
        if state.Scanline < PpuState.VBlankScanline - 1 then
            state.SprHeld.[HeldAddrLine] <- byte (state.Scanline + 1)
            state.SprHeld.[HeldAddrFrom] <- byte (max 0 (dot - FetchStart + 2))

    let private fetchFromAddr (state: PpuState) (bus: PpuBus) (line: int) (first: int) : unit =
        let slotAddr (i: int) = pickedAddrAt state (FetchStart + i * 8)

        if first >= Slots || slotAddr first = first * 4 then
            fetchPicked state bus line state.Ctrl first (Slots - 1) 0
        else
            let held = state.SprHeld
            let count = held.[HeldCount]
            let picked = Array.sub held HeldPicked (Slots * 4)

            for i in int count * 4 .. Slots * 4 - 1 do
                picked.[i] <- 0xFFuy

            let kept = Array.copy picked

            for i in first .. Slots - 1 do
                let addr = slotAddr i

                for k in 0..3 do
                    let at = if addr + k >= Frozen then 0 else addr + k
                    held.[HeldPicked + i * 4 + k] <- picked.[at]

            held.[HeldCount] <- byte Slots
            fetchPicked state bus line state.Ctrl first (Slots - 1) 0
            Array.blit kept 0 held HeldPicked (Slots * 4)
            held.[HeldCount] <- count

    let drivesOamBus (state: PpuState) : bool =
        state.Scanline < PpuState.VBlankScanline - 1 && state.Mask &&& Layers <> 0uy

    let oamOnBus (state: PpuState) : byte =
        PpuState.clearOamAddrInFetch state
        let dot = state.Cycle

        if dot = 0 then
            let line =
                if state.Scanline = 0 then
                    PpuState.VBlankScanline - 2
                else
                    state.Scanline - 1

            evalAt state line (startOf state line) 256 0
        elif dot < EvalStart then
            0xFFuy
        elif dot < FetchStart then
            evalAt state state.Scanline (startOf state state.Scanline) dot WantBus
        else
            evalAt state state.Scanline (startOf state state.Scanline) 256 (pickedAddrAt state dot % Frozen)

    let pickedByte (state: PpuState) (slot: int) (part: int) : byte =
        if state.Scanline < PpuState.VBlankScanline - 1 then
            evalAt state state.Scanline (startOf state state.Scanline) 256 (slot * 4 + part)
        else
            0xFFuy

    let private paintTo (state: PpuState) (upTo: int) : unit =
        let held = state.SprHeld
        let from = int held.[HeldPainted]

        if held.[HeldStopped] = 0uy && upTo > from then
            for i in 0 .. Slots - 1 do
                let x = int held.[HeldX + i]
                let lo = int held.[HeldLo + i]
                let hi = int held.[HeldHi + i]

                for px in max from x .. min upTo (x + 8) - 1 do
                    let shift = 7 - (px - x)
                    let color = ((lo >>> shift) &&& 1) ||| (((hi >>> shift) &&& 1) <<< 1)

                    if color <> 0 && state.SprLine.[px] = 0uy then
                        state.SprLine.[px] <- byte color ||| ((held.[HeldInfo + i] &&& 0x0Fuy) <<< 2)

            held.[HeldPainted] <- byte (min upTo 255)

    let private startLine (state: PpuState) : unit =
        FastArray.fillBytes state.SprLine 0 256 0uy
        state.SprHeld.[HeldInUse] <- 1uy
        state.SprHeld.[HeldPainted] <- 0uy

    let private markLine (state: PpuState) (scanline: int) : unit =
        state.SprHeld.[HeldLine] <- byte scanline
        state.SprHeld.[HeldFrame] <- byte (state.FrameCount &&& 0xFFUL)

    let private isVisible (state: PpuState) =
        state.Scanline < PpuState.VBlankScanline - 1

    let private isDrawing (state: PpuState) = isVisible state && state.Cycle < 256

    let private loadLine (state: PpuState) (bus: PpuBus) (line: int) : unit =
        pickFor state line (spriteHeight state.Ctrl)
        fetchPicked state bus line state.Ctrl 0 (Slots - 1) 0

    let private pickAtDot (state: PpuState) (dot: int) : unit =
        let height = spriteHeight state.Ctrl

        if dot < EvalStart then
            pickFor state (state.Scanline - 1) height
            let held = state.SprHeld
            let cleared = min 32 (max 0 (dot / 2))
            FastArray.fillBytes held HeldPicked cleared 0xFFuy
        else
            pickFor state state.Scanline height

            if dot < FetchStart then
                let held = state.SprHeld
                let mutable left = dot - EvalStart
                let mutable n = 0
                let mutable count = 0

                while n < 64 && left > 0 do
                    let row = state.Scanline - int state.Oam.[n * 4 + OamY]

                    if row >= 0 && row < height then
                        left <- left - 8

                        if left >= 0 then
                            count <- count + 1
                    else
                        left <- left - 2

                    n <- n + 1

                held.[HeldCount] <- byte (min count (int held.[HeldCount]))

    let holdShift (state: PpuState) (bus: PpuBus) : unit =
        let held = state.SprHeld
        let first = state.Cycle + PpuBackground.ShiftDelay
        let stop = first + 2
        keepSmear state stop
        stopAddr state stop

        if isDrawing state then
            if held.[HeldInUse] = 0uy then
                loadLine state bus (state.Scanline - 1)
                startLine state
                held.[HeldStopped] <- 0uy

            paintTo state (min 256 first)

            for i in 0 .. Slots - 1 do
                let x = int held.[HeldX + i]

                if x < first then
                    let drawn = min 8 (first - x)
                    held.[HeldX + i] <- 0uy
                    held.[HeldLo + i] <- byte ((int held.[HeldLo + i] <<< drawn) &&& 0xFF)
                    held.[HeldHi + i] <- byte ((int held.[HeldHi + i] <<< drawn) &&& 0xFF)
                    held.[HeldInfo + i] <- held.[HeldInfo + i] ||| InfoReady

            if held.[HeldNext] = 0uy then
                pickAtDot state stop

            markLine state state.Scanline
        else
            if held.[HeldInUse] = 0uy then
                if isVisible state then
                    let fetched = min Slots (max 0 ((stop - FetchStart) / 8))
                    let height = spriteHeight state.Ctrl
                    pickFor state (state.Scanline - 1) height
                    fetchPicked state bus (state.Scanline - 1) state.Ctrl fetched (Slots - 1) 256
                    pickFor state state.Scanline height
                    fetchPicked state bus state.Scanline state.Ctrl 0 (fetched - 1) 0
                else
                    loadLine state bus (PpuState.VBlankScanline - 2)

            held.[HeldInUse] <- 0uy
            markLine state (state.Scanline + 1)

            if not (isVisible state) || stop <= CountStart then
                for i in 0 .. Slots - 1 do
                    held.[HeldInfo + i] <- held.[HeldInfo + i] ||| InfoReady

        held.[HeldNext] <- 0uy
        held.[HeldStopped] <- 1uy

    let private counting (state: PpuState) (line: int) (slot: int) : bool =
        let held = state.SprHeld

        held.[HeldInfo + slot] &&& InfoReady = 0uy
        && held.[HeldLine] = byte line
        && held.[HeldFrame] = byte (state.FrameCount &&& 0xFFUL)

    let private hasDots (state: PpuState) : bool =
        let held = state.SprHeld
        let mutable any = 0uy

        for i in 0 .. Slots - 1 do
            any <- any ||| held.[HeldLo + i] ||| held.[HeldHi + i]

        any <> 0uy

    let private slipOneDot (state: PpuState) : unit =
        let held = state.SprHeld

        for i in 0 .. Slots - 1 do
            if held.[HeldX + i] <> 0uy then
                let lo = held.[HeldLo + i]
                let hi = held.[HeldHi + i]
                let color = (lo >>> 7) ||| ((hi >>> 7) <<< 1)

                if color <> 0uy && state.SprLine.[0] = 0uy then
                    state.SprLine.[0] <- color ||| ((held.[HeldInfo + i] &&& 0x0Fuy) <<< 2)

                held.[HeldLo + i] <- byte ((int lo <<< 1) &&& 0xFF)
                held.[HeldHi + i] <- byte ((int hi <<< 1) &&& 0xFF)

    let resumeShift (state: PpuState) (bus: PpuBus) : unit =
        let held = state.SprHeld
        let first = state.Cycle + PpuBackground.ShiftDelay
        resumeAddr state (first + 2)

        if fetchesLine state then
            smearOam state

        if isDrawing state then
            if held.[HeldInUse] = 0uy then
                startLine state

            for i in 0 .. Slots - 1 do
                let x = int held.[HeldX + i]

                held.[HeldX + i] <-
                    byte (
                        if counting state state.Scanline i then
                            max x first
                        else
                            first
                    )

                held.[HeldInfo + i] <- held.[HeldInfo + i] &&& ~~~InfoReady

            held.[HeldPainted] <- byte (min 255 first)
            held.[HeldNext] <- if first + 2 >= EvalStart then 1uy else 0uy
        elif state.Scanline < PpuState.VBlankScanline - 2 then
            let start = first + 2
            let kept = min Slots ((start - FetchStart + 3) / 8)

            for i in 0 .. kept - 1 do
                if start > CountStart && not (counting state (state.Scanline + 1) i) then
                    held.[HeldX + i] <- 0uy

                held.[HeldInfo + i] <- held.[HeldInfo + i] &&& ~~~InfoReady

            fetchFromAddr state bus state.Scanline kept
            startLine state
        elif
            not (isVisible state)
            && (state.Scanline < PpuState.PreRenderScanline || first + 2 <= FetchStart)
        then
            fetchPicked state bus (PpuState.PreRenderScanline &&& 0xFF) state.Ctrl 0 (Slots - 1) 0

            if hasDots state then
                startLine state

                if state.FrameCount &&& 1UL = 1UL then
                    slipOneDot state

        held.[HeldStopped] <- 0uy

    let resizeFetch (state: PpuState) (bus: PpuBus) (ctrl: byte) : unit =
        let held = state.SprHeld

        let changed =
            (state.Ctrl ^^^ ctrl)
            &&& (if is8x16 state.Ctrl && is8x16 ctrl then
                     PpuState.CtrlSpriteSize
                 else
                     PpuState.CtrlSpriteSize ||| PpuState.CtrlSpritePattern)

        if changed <> 0uy && state.Mask &&& Layers <> 0uy then
            if isDrawing state then
                if held.[HeldInUse] = 0uy then
                    loadLine state bus (state.Scanline - 1)
                    startLine state
            elif state.Scanline < PpuState.VBlankScanline - 2 then
                if held.[HeldInUse] = 0uy then
                    loadLine state bus state.Scanline
                    startLine state

                let fetched = min Slots (max 0 ((state.Cycle - 252) / 8))
                fetchPicked state bus state.Scanline ctrl fetched (Slots - 1) 0

    let private renderHeld (state: PpuState) (bus: PpuBus) (scanline: int) : unit =
        paintTo state 256

        for px in 0..255 do
            let dot = state.SprLine.[px]

            if dot <> 0uy then
                let bgOpaque = state.BgLine.[px] <> 0uy
                let mask = PpuState.maskAt state px

                if PpuState.shows mask PpuState.MaskSprEnable PpuState.MaskSprLeftClip px then
                    if
                        dot &&& (InfoZero <<< 2) <> 0uy
                        && bgOpaque
                        && px <> 255
                        && PpuState.shows mask PpuState.MaskBgEnable PpuState.MaskBgLeftClip px
                    then
                        state.Status <- state.Status ||| PpuState.SpriteZeroHit

                    if (dot &&& (InfoBehind <<< 2) = 0uy || not bgOpaque) && not bus.SkipPixels then
                        let color = bus.Read(0x3F10us + uint16 (dot &&& 0x0Fuy)) &&& 0x3Fuy
                        state.FrameBuffer.[scanline * 256 + px] <- bus.Palette.[int color]

#if !FABLE_COMPILER
    let private fitsWhole (slots: S[]) (count: int) : bool =
        let mutable at = 0

        while at < count && (FastArray.itemUnchecked at slots).X <= 248 do
            at <- at + 1

        at = count

    let private opaqueBg (line: byte[]) (x: int) : int =
        let dots =
            System.Runtime.CompilerServices.Unsafe.ReadUnaligned<uint64>(
                &
                    System.Runtime.CompilerServices.Unsafe.Add(
                        &System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference line,
                        x
                    )
            )

        let set =
            (((dots &&& 0x7F7F7F7F7F7F7F7FUL) + 0x7F7F7F7F7F7F7F7FUL) ||| dots)
            &&& 0x8080808080808080UL

        int (((set >>> 7) * 0x8040201008040201UL) >>> 56)

    let private renderWhole (state: PpuState) (bus: PpuBus) (scanline: int) (slots: S[]) (count: int) : unit =
        let mask = state.Mask

        for at in 0 .. count - 1 do
            let slot = FastArray.itemUnchecked at slots
            let dots = int (slot.Lo ||| slot.Hi)

            if dots <> 0 then
                let x = slot.X
                let bg = opaqueBg state.BgLine x
                let inside = if x < 8 then (1 <<< x) - 1 else 0xFF

                if slot.OamIdx = 0 && mask &&& PpuState.MaskBgEnable <> 0uy then
                    let clips = PpuState.MaskBgLeftClip ||| PpuState.MaskSprLeftClip
                    let seen = if mask &&& clips = clips then 0xFF else inside
                    let last = if x = 248 then 0xFE else 0xFF

                    if dots &&& bg &&& seen &&& last <> 0 then
                        state.Status <- state.Status ||| PpuState.SpriteZeroHit

                if not bus.SkipPixels then
                    let mutable taken = if slot.BehindBg then bg else 0

                    for before in 0 .. at - 1 do
                        let other = FastArray.itemUnchecked before slots
                        let apart = x - other.X

                        if apart > -8 && apart < 8 then
                            let theirs = int (other.Lo ||| other.Hi)
                            taken <- taken ||| (if apart >= 0 then theirs <<< apart else theirs >>> -apart)

                    let mutable left =
                        dots
                        &&& ~~~taken
                        &&& (if mask &&& PpuState.MaskSprLeftClip <> 0uy then
                                 0xFF
                             else
                                 inside)

                    let from = scanline * 256 + x + 7
                    let colors = 0x10 + int slot.Palette * 4

                    while left <> 0 do
                        let bit = System.Numerics.BitOperations.TrailingZeroCount left
                        left <- left &&& (left - 1)
                        let color = ((int slot.Lo >>> bit) &&& 1) ||| (((int slot.Hi >>> bit) &&& 1) <<< 1)

                        FastArray.setUnchecked
                            (from - bit)
                            bus.Palette.[int bus.PaletteRam.[(colors + color) &&& 0x1F] &&& 0x3F]
                            state.FrameBuffer
#endif

    let private renderSlots (state: PpuState) (bus: PpuBus) (scanline: int) (slots: S[]) (count: int) : PpuState =
        if state.Mask &&& PpuState.MaskSprEnable = 0uy || count = 0 then
            state
#if !FABLE_COMPILER
        elif state.TintedTo <= 0 && fitsWhole slots count then
            renderWhole state bus scanline slots count
            state
#endif
        else
            let baseIdx = scanline * 256
            let mutable sprite0Hit = false

            let claims = state.SprClaims
            let claimGen = claims.[ClaimGen] + 1
            claims.[ClaimGen] <- claimGen

            for slotIdx = 0 to count - 1 do
                let slot = FsNes.Core.FastArray.itemUnchecked slotIdx slots
#if FABLE_COMPILER
                for bit = 0 to 7 do
#else
                let mutable bits = int (slot.Lo ||| slot.Hi)

                while bits <> 0 do
                    let bit = 7 - System.Numerics.BitOperations.TrailingZeroCount bits
                    bits <- bits &&& (bits - 1)
#endif
                    let px = slot.X + bit

                    if px < 256 then
                        let shift = 7 - bit

                        let colorBit =
                            ((int slot.Lo >>> shift) &&& 1) ||| (((int slot.Hi >>> shift) &&& 1) <<< 1)

                        if colorBit <> 0 then
                            let bgOpaque = FsNes.Core.FastArray.itemUnchecked px state.BgLine <> 0uy

                            let shown =
                                px >= state.TintedTo
                                || PpuState.shows state.TintLine.[px] PpuState.MaskSprEnable PpuState.MaskSprLeftClip px

                            if slot.OamIdx = 0 && bgOpaque && shown && px <> 255 then
                                let leftClipActive =
                                    px < 8
                                    && (state.Mask &&& PpuState.MaskBgLeftClip = 0uy
                                        || state.Mask &&& PpuState.MaskSprLeftClip = 0uy)

                                if state.Mask &&& PpuState.MaskBgEnable <> 0uy && not leftClipActive then
                                    sprite0Hit <- true

                            if FsNes.Core.FastArray.itemUnchecked px claims <> claimGen then
                                FsNes.Core.FastArray.setUnchecked px claimGen claims

                                let shouldDraw = not slot.BehindBg || not bgOpaque

                                let notMasked = px >= 8 || state.Mask &&& PpuState.MaskSprLeftClip <> 0uy

                                if shouldDraw && shown && notMasked && not bus.SkipPixels then
#if FABLE_COMPILER
                                    let palAddr = 0x3F10us + uint16 (int slot.Palette * 4 + colorBit)

                                    let color =
                                        FsNes.Core.FastArray.itemUnchecked
                                            (int (bus.Read(palAddr)) &&& 0x3F)
                                            bus.Palette
#else
                                    let color =
                                        bus.Palette.[int
                                                         bus.PaletteRam.[(0x10 + int slot.Palette * 4 + colorBit)
                                                                         &&& 0x1F]
                                                     &&& 0x3F]
#endif
                                    FsNes.Core.FastArray.setUnchecked (baseIdx + px) color state.FrameBuffer

            if sprite0Hit then
                state.Status <- state.Status ||| PpuState.SpriteZeroHit

            state

    [<Literal>]
    let private HitDelay = 2

    let private zeroRowBits (state: PpuState) (bus: PpuBus) (row: int) : byte =
        let oam = state.Oam
        let attrs = oam.[OamAttr]
        let height = spriteHeight state.Ctrl
        let tileRow = if attrs &&& AttrFlipV <> 0uy then height - 1 - row else row
        let suppressed = bus.SuppressA12
        bus.SuppressA12 <- true

        let bits =
            bus.Read(spritePatternAddr state.Ctrl oam.[OamTile] tileRow 0)
            ||| bus.Read(spritePatternAddr state.Ctrl oam.[OamTile] tileRow 1)

        bus.SuppressA12 <- suppressed

        if attrs &&& AttrFlipH <> 0uy then
            reverseBits bits
        else
            bits

    let private zeroHitBy (state: PpuState) (bus: PpuBus) (row: int) (cycle: int) : bool =
        let x = int state.Oam.[OamX]
        let opaque = int (zeroRowBits state bus row)
        let clip = PpuState.MaskBgLeftClip ||| PpuState.MaskSprLeftClip
        let mutable px = if state.Mask &&& clip = clip then x else max x 8
        let last = min (x + 7) (cycle - HitDelay)
        let mutable hit = false

        while not hit && px <= last do
            hit <-
                (opaque >>> (7 - (px - x))) &&& 1 <> 0
                && (px >= state.TintedTo
                    || (let mask = state.TintLine.[px]

                        PpuState.shows mask PpuState.MaskBgEnable PpuState.MaskBgLeftClip px
                        && PpuState.shows mask PpuState.MaskSprEnable PpuState.MaskSprLeftClip px))
                && PpuBackground.isOpaqueAt state bus px

            px <- px + 1

        hit

    let private heldZeroHitBy (state: PpuState) (bus: PpuBus) : bool =
        let last = state.Cycle - HitDelay
        paintTo state (last + 1)
        let mutable px = 0
        let mutable hit = false

        while not hit && px <= last do
            let mask = PpuState.maskAt state px

            hit <-
                state.SprLine.[px] &&& (InfoZero <<< 2) <> 0uy
                && PpuState.shows mask PpuState.MaskBgEnable PpuState.MaskBgLeftClip px
                && PpuState.shows mask PpuState.MaskSprEnable PpuState.MaskSprLeftClip px
                && PpuBackground.isOpaqueAt state bus px

            px <- px + 1

        hit

#if !FABLE_COMPILER
    let zeroHitLine (state: PpuState) (bus: PpuBus) : int =
        if state.SprHeld.[HeldInUse] <> 0uy then
            state.Scanline - 1
        else
            let top = int state.Oam.[OamY] + 1
            let height = spriteHeight state.Ctrl
            let mutable row = max 0 (state.Scanline - top)

            while row < height && bus.SuppressDuringRender && zeroRowBits state bus row = 0uy do
                row <- row + 1

            if row < height && top + row < PpuState.VBlankScanline - 1 then
                top + row
            else
                System.Int32.MaxValue

#endif
    let settleZeroHit (state: PpuState) (bus: PpuBus) : unit =
        let enabled = PpuState.MaskBgEnable ||| PpuState.MaskSprEnable

        if
            state.Status &&& PpuState.SpriteZeroHit <> 0uy
            || state.Mask &&& enabled <> enabled
            || state.Scanline >= PpuState.VBlankScanline - 1
            || state.Cycle >= 256
        then
            ()
        elif state.SprHeld.[HeldInUse] <> 0uy then
            if heldZeroHitBy state bus then
                state.Status <- state.Status ||| PpuState.SpriteZeroHit
        elif state.Cycle >= int state.Oam.[OamX] + HitDelay then
            let row = state.Scanline - (int state.Oam.[OamY] + 1)

            if row >= 0 && row < spriteHeight state.Ctrl && zeroHitBy state bus row state.Cycle then
                state.Status <- state.Status ||| PpuState.SpriteZeroHit

#if FABLE_COMPILER
    let renderSprites (state: PpuState) (bus: PpuBus) (scanline: int) (slots: S[]) : PpuState =
        renderSlots state bus scanline slots slots.Length
#else
    let internal renderSpritesV (state: PpuState) (bus: PpuBus) (scanline: int) (count: int) : PpuState =
        renderSlots state bus scanline state.SpriteSlots count

    let evaluateSprites (state: PpuState) (bus: PpuBus) (scanline: int) : PpuState * SpriteSlot[] =
        let count = evaluateSpritesV state bus scanline

        if count = 0 then
            (state, noRecords)
        else
            (state,
             Array.sub state.SpriteSlots 0 count
             |> Array.map (fun v ->
                 ({ X = v.X
                    Lo = v.Lo
                    Hi = v.Hi
                    Palette = v.Palette
                    BehindBg = v.BehindBg
                    OamIdx = v.OamIdx }
                 : SpriteSlot)))

    let renderSprites (state: PpuState) (bus: PpuBus) (scanline: int) (slots: SpriteSlot[]) : PpuState =
        if state.Mask &&& PpuState.MaskSprEnable = 0uy || slots.Length = 0 then
            state
        else
            renderSlots
                state
                bus
                scanline
                (slots
                 |> Array.map (fun r ->
                     ({ X = r.X
                        Lo = r.Lo
                        Hi = r.Hi
                        Palette = r.Palette
                        BehindBg = r.BehindBg
                        OamIdx = r.OamIdx }
                     : SlotV)))
                slots.Length
#endif

#if !FABLE_COMPILER
    let internal nextLatchLine (state: PpuState) (from: int) : int =
        let oam = state.Oam
        let mutable next = System.Int32.MaxValue

        for n in 0..63 do
            let top = int oam.[n * 4 + OamY] + 1

            if oam.[n * 4 + OamTile] >= 0xFCuy && top + 16 > from then
                next <- min next (max top from)

        next

#endif
    let private drawOrHold (state: PpuState) (bus: PpuBus) (scanline: int) : bool =
        if state.SprHeld.[HeldInUse] <> 0uy then
#if !FABLE_COMPILER
            bus.ForgetLine scanline
#endif
            renderHeld state bus scanline
            state.SprHeld.[HeldInUse] <- 0uy

            if state.SprHeld.[HeldNext] <> 0uy then
                state.SprHeld.[HeldNext] <- 0uy

                true
            else
                false
        else
#if FABLE_COMPILER
            let _, slots = evaluateSprites state bus scanline
            renderSprites state bus scanline slots |> ignore
#else
            let count = evaluateSpritesV state bus scanline

            bus.KeepSprites(state, scanline, count)

            if count > 0 then
                renderSpritesV state bus scanline count |> ignore
#endif
            false

    let private drawAny (state: PpuState) (bus: PpuBus) (scanline: int) : unit =
        let held = drawOrHold state bus scanline
        let start = startOf state scanline

        if start <> 0 then
            keepStart state

        if (held || start <> 0) && scanline < PpuState.VBlankScanline - 2 then
            if not held then
                evalAt state scanline start 256 WantPicked |> ignore

            fetchFromAddr state bus scanline 0
            startLine state

    let drawLine (state: PpuState) (bus: PpuBus) (scanline: int) : unit =
        if not (PpuState.hasNoSprite state scanline) then
            drawAny state bus scanline
