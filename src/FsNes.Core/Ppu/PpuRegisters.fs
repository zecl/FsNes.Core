namespace FsNes.Core.Ppu

module PpuRegisters =

    [<Struct; NoComparison; NoEquality>]
    type StatusReadResult =
        { Data: byte
          State: PpuState
          NmiUpdate: NmiLatchUpdate }

    [<Struct; NoComparison; NoEquality>]
    type CtrlWriteResult =
        { State: PpuState
          NmiUpdate: NmiLatchUpdate }

    let private (|AtVblankNmiRace|_|) (state: PpuState) =
        if state.Scanline = PpuState.VBlankScanline && state.Cycle < 3 then
            Some(state.Cycle = 0)
        else
            None

    let private vramStep (ctrl: byte) : uint16 =
        if ctrl &&& PpuState.VramIncStep <> 0uy then 32us else 1us

    let writeCtrl (state: PpuState) (value: byte) : PpuState =
        let t = (state.T &&& 0xF3FFus) ||| (uint16 (value &&& 0x03uy) <<< 10)
        state.Ctrl <- value
        state.T <- t
        PpuState.driveOpenBus state value
        state

    let writeMask (state: PpuState) (value: byte) : PpuState =
        PpuState.clearOamAddrInFetch state
        PpuState.keepTint state value
        state.Mask <- value
        PpuState.clearOamAddrInFetch state
        PpuState.driveOpenBus state value
        state

    let readStatusAt (state: PpuState) : StatusReadResult =
        let rawData = state.Status

        let statusBits =
            match state with
            | AtVblankNmiRace true -> rawData &&& ~~~PpuState.VBlankFlag
            | _ -> rawData

        let data = (statusBits &&& 0xE0uy) ||| (state.OpenBus &&& 0x1Fuy)

        if rawData &&& PpuState.VBlankFlag <> 0uy then
            state.Status <- state.Status &&& 0x60uy

        state.W <- false
        PpuState.driveOpenBusStatus state data
        let state' = state

        let nmiUpdate =
            match state with
            | AtVblankNmiRace _ -> Disarm
            | _ -> Unchanged

        { Data = data
          State = state'
          NmiUpdate = nmiUpdate }

    let writeCtrlAt (state: PpuState) (value: byte) : CtrlWriteResult =
        let armsNmi =
            value &&& PpuState.NmiEnable <> 0uy
            && state.Ctrl &&& PpuState.NmiEnable = 0uy
            && state.Status &&& PpuState.VBlankFlag <> 0uy
            && state.Scanline <> PpuState.PreRenderScanline

        let disarmsNmi =
            state.Scanline = PpuState.VBlankScanline
            && value &&& PpuState.NmiEnable = 0uy
            && state.Cycle < 3

        let nmiUpdate =
            if disarmsNmi then Disarm
            elif armsNmi then Arm
            else Unchanged

        { State = writeCtrl state value
          NmiUpdate = nmiUpdate }

    let writeOamAddr (state: PpuState) (value: byte) : PpuState =
        state.OamAddr <- value
        PpuState.clearOamAddrInFetch state
        PpuState.driveOpenBus state value
        state

    let readOamData (state: PpuState) : byte =
        PpuState.clearOamAddrInFetch state
        state.Oam.[int state.OamAddr]

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let private storeOam (state: PpuState) (value: byte) : unit =
        let at = int state.OamAddr

        let masked = if at &&& 3 = 2 then value &&& 0xE3uy else value

        if at &&& 3 = 0 && state.Oam.[at] <> masked then
            state.OamIndexFor <- Unchecked.defaultof<byte[]>

        state.Oam.[at] <- masked
        state.OamAddr <- (state.OamAddr + 1uy) &&& 0xFFuy

    let writeOamData (state: PpuState) (value: byte) : PpuState =
        if PpuState.isRendering state then
            state.OamAddr <- (state.OamAddr + 4uy) &&& 0xFCuy
            PpuState.clearOamAddrInFetch state
        else
            storeOam state value
#if !FABLE_COMPILER
            state.OamSeen <- false
#endif

        PpuState.driveOpenBus state value
        state

    let writeOamBlock (state: PpuState) (source: byte[]) (from: int) (count: int) : unit =
        for i in from .. from + count - 1 do
            storeOam state source.[i]

#if !FABLE_COMPILER
        state.OamSeen <- false
#endif

        PpuState.driveOpenBus state source.[from + count - 1]

    let writeScroll (state: PpuState) (value: byte) : PpuState =
        if not state.W then
            state.T <- (state.T &&& 0xFFE0us) ||| uint16 (value >>> 3)
            state.X <- value &&& 0x07uy
            state.ScrollX <- value
            state.W <- true
            PpuState.driveOpenBus state value
            state
        else
            state.T <-
                (state.T &&& 0x8C1Fus)
                ||| (uint16 (value &&& 0x07uy) <<< 12)
                ||| (uint16 (value >>> 3) <<< 5)

            state.ScrollY <- value
            state.W <- false
            PpuState.driveOpenBus state value
            state

    let writePpuAddr (state: PpuState) (value: byte) : PpuState =
        if not state.W then
            state.T <- (state.T &&& 0x00FFus) ||| (uint16 (value &&& 0x3Fuy) <<< 8)
            state.W <- true
            PpuState.driveOpenBus state value
            state
        else
            let t = (state.T &&& 0xFF00us) ||| uint16 value
            state.T <- t
            state.V <- t
            state.W <- false
            PpuState.driveOpenBus state value
            state

    let inline dotStamp (state: PpuState) : uint32 =
        (uint32 state.FrameCount * 89342u + uint32 (state.Scanline * 341 + state.Cycle))
        >>> 0

    [<Literal>]
    let DataReadIgnoreDots = 6u

    let readPpuData (state: PpuState) (bus: PpuBus) : byte * PpuState =
        let stamp = dotStamp state

        if (stamp - state.DataReadStamp) >>> 0 < DataReadIgnoreDots then
            (state.OpenBus, state)
        else

            state.DataReadStamp <- stamp
            let addr = state.V &&& 0x3FFFus
            let v = state.V + vramStep state.Ctrl

            if addr >= 0x3F00us then
                let bits =
                    if state.Mask &&& PpuState.MaskGreyscale <> 0uy then
                        0x30uy
                    else
                        0x3Fuy

                let data = (bus.Read(addr) &&& bits) ||| (state.OpenBus &&& 0xC0uy)

                state.V <- v
                state.ReadBuf <- bus.Read(addr &&& 0x2FFFus)
                PpuState.driveOpenBusPalette state data
                (data, state)
            else
                let old = state.ReadBuf
                state.V <- v
                state.ReadBuf <- bus.ReadData(addr)
                PpuState.driveOpenBus state old
                (old, state)

    let writePpuData (state: PpuState) (bus: PpuBus) (value: byte) : PpuState =
        bus.Write(state.V &&& 0x3FFFus, value)
        state.V <- state.V + vramStep state.Ctrl
        PpuState.driveOpenBus state value
        state
