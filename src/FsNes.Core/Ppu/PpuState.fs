namespace FsNes.Core.Ppu

open FsNes.Core

type NmiLatchUpdate =
    | Unchanged
    | Arm
    | Disarm

#if !FABLE_COMPILER
[<Struct; NoEquality; NoComparison>]
type SlotV =
    { X: int
      Lo: byte
      Hi: byte
      Palette: byte
      BehindBg: bool
      OamIdx: int }
#endif

[<NoComparison; NoEquality>]
type PpuState =
    { mutable Ctrl: byte
      mutable Mask: byte
      mutable Status: byte
      mutable OamAddr: byte
      Oam: byte[]

      mutable V: uint16
      mutable T: uint16
      mutable X: byte
      mutable W: bool

      mutable ScrollX: byte
      mutable ScrollY: byte

      mutable FrameScrollX: byte
      mutable FrameScrollY: byte
      mutable FrameScrollNt: byte

      mutable ReadBuf: byte
      mutable DataReadStamp: uint32
      mutable OpenBus: byte
      mutable OpenBusAge: int

      mutable Scanline: int
      mutable Cycle: int
      mutable FrameCount: uint64

      FrameBuffer: uint32[]

      BgLine: byte[]

      BgSrcColorBit: byte[]
      BgSrcPal: byte[]
      BgHeld: byte[]
      SprHeld: byte[]
      SprLine: byte[]
      SprClaims: int[]
      BgPalBuf: uint32[]

      TintLine: byte[]
      mutable TintedTo: int

      BackdropLine: byte[]
      mutable BackdropTo: int

      OamIndexLo: int[]
      OamIndexHi: int[]

      mutable OamIndexFor: byte[]

      mutable OamCrowded: bool

      OamNearby: byte[]

#if !FABLE_COMPILER
      SpriteSlots: SlotV[]

      mutable OamSeen: bool
#endif

      mutable BgFetchTile: int

      mutable BgFetchV: uint16

    }

module PpuState =

    [<Literal>]
    let VBlankFlag = 0x80uy

    [<Literal>]
    let SpriteZeroHit = 0x40uy

    [<Literal>]
    let SpriteOverflow = 0x20uy

    [<Literal>]
    let NmiEnable = 0x80uy

    [<Literal>]
    let CtrlSpriteSize = 0x20uy

    [<Literal>]
    let CtrlBgPattern = 0x10uy

    [<Literal>]
    let CtrlSpritePattern = 0x08uy

    [<Literal>]
    let VramIncStep = 0x04uy

    [<Literal>]
    let MaskSprEnable = 0x10uy

    [<Literal>]
    let MaskBgEnable = 0x08uy

    [<Literal>]
    let MaskSprLeftClip = 0x04uy

    [<Literal>]
    let MaskBgLeftClip = 0x02uy

    [<Literal>]
    let MaskGreyscale = 0x01uy

    [<Literal>]
    let MaskTint = 0xE1uy

    [<Literal>]
    let VBlankScanline = 241

    [<Literal>]
    let PreRenderScanline = 261

    let create () : PpuState =
        { Ctrl = 0uy
          Mask = 0uy
          Status = 0uy
          OamAddr = 0uy
          Oam = Array.zeroCreate 256
          V = 0us
          T = 0us
          X = 0uy
          W = false
          ScrollX = 0uy
          ScrollY = 0uy
          FrameScrollX = 0uy
          FrameScrollY = 0uy
          FrameScrollNt = 0uy
          ReadBuf = 0uy
          DataReadStamp = 0xFFFFFFF0u
          OpenBus = 0uy
          OpenBusAge = 0
          Scanline = 0
          Cycle = 0
          FrameCount = 0UL
          FrameBuffer = Array.zeroCreate (256 * 240)
          BgLine = Array.zeroCreate 256
          BgSrcColorBit = Array.zeroCreate (36 * 8)
          BgSrcPal = Array.zeroCreate (36 * 8)
          BgHeld = Array.zeroCreate 16
          SprHeld = Array.zeroCreate 78
          SprLine = Array.zeroCreate 256
          SprClaims = Array.zeroCreate 257
          BgPalBuf = Array.zeroCreate 32
          TintLine = Array.zeroCreate 256
          TintedTo = 0
          BackdropLine = Array.zeroCreate 256
          BackdropTo = 0
          OamIndexLo = Array.zeroCreate VBlankScanline
          OamIndexHi = Array.zeroCreate VBlankScanline
          OamIndexFor = Unchecked.defaultof<byte[]>
          OamCrowded = false
          OamNearby = Array.zeroCreate VBlankScanline
#if !FABLE_COMPILER
          SpriteSlots = Array.zeroCreate 8
          OamSeen = false
#endif
          BgFetchTile = -1
          BgFetchV = 0us }

    let initial: PpuState = create ()

    let clone (s: PpuState) : PpuState = { s with Ctrl = s.Ctrl }

    let forgetWork (s: PpuState) : unit =
        Array.fill s.BgSrcColorBit 0 s.BgSrcColorBit.Length 0uy
        Array.fill s.BgSrcPal 0 s.BgSrcPal.Length 0uy
        Array.fill s.SprLine 0 s.SprLine.Length 0uy
        Array.fill s.SprClaims 0 s.SprClaims.Length 0
        Array.fill s.BgPalBuf 0 s.BgPalBuf.Length 0u
        Array.fill s.TintLine 0 s.TintLine.Length 0uy
        s.TintedTo <- 0
        Array.fill s.BackdropLine 0 s.BackdropLine.Length 0uy
        s.BackdropTo <- 0
        Array.fill s.OamIndexLo 0 s.OamIndexLo.Length 0
        Array.fill s.OamIndexHi 0 s.OamIndexHi.Length 0
        s.OamIndexFor <- Unchecked.defaultof<byte[]>
        s.OamCrowded <- false
        Array.fill s.OamNearby 0 s.OamNearby.Length 0uy
#if !FABLE_COMPILER
        System.Array.Clear s.SpriteSlots
#endif
        s.BgFetchTile <- -1

    [<Literal>]
    let OpenBusFrames = 36

    let driveOpenBus (state: PpuState) (value: byte) : unit =
        state.OpenBus <- value
        state.OpenBusAge <- 0

    let driveOpenBusStatus (state: PpuState) (value: byte) : unit =
        state.OpenBus <- value
        state.OpenBusAge <- state.OpenBusAge &&& 0x0000FF

    let driveOpenBusPalette (state: PpuState) (value: byte) : unit =
        state.OpenBus <- value
        state.OpenBusAge <- state.OpenBusAge &&& 0xFF0000

    let private decayBits (state: PpuState) (age: int) (shift: int) (bits: byte) : int =
        if (age >>> shift) &&& 0xFF >= OpenBusFrames then
            state.OpenBus <- state.OpenBus &&& ~~~bits
            age &&& ~~~(0xFF <<< shift)
        else
            age

    let decayOpenBus (state: PpuState) : unit =
        if state.OpenBus <> 0uy then
            let low = decayBits state (state.OpenBusAge + 0x010101) 0 0x1Fuy
            let middle = decayBits state low 8 0x20uy
            state.OpenBusAge <- decayBits state middle 16 0xC0uy

    let tallSprites (ctrl: byte) : bool = ctrl &&& CtrlSpriteSize <> 0uy

    let isRendering (state: PpuState) : bool =
        (state.Scanline < 240 || state.Scanline = PreRenderScanline)
        && state.Mask &&& (MaskBgEnable ||| MaskSprEnable) <> 0uy

    [<Literal>]
    let private TintDelay = 2

    [<Literal>]
    let LayerDelay = 3

    let keepMask (state: PpuState) (mask: byte) (upTo: int) : unit =
        if upTo > state.TintedTo then
            FastArray.fillBytes state.TintLine state.TintedTo (upTo - state.TintedTo) mask
            state.TintedTo <- upTo

    let keepTint (state: PpuState) (next: byte) : unit =
        let changed = state.Mask ^^^ next

        if changed <> 0uy && state.Scanline < 240 && state.Cycle < 256 then
            let at = state.Cycle - TintDelay
            keepMask state state.Mask at

            if changed &&& ~~~MaskTint <> 0uy then
                keepMask state ((state.Mask &&& ~~~MaskTint) ||| (next &&& MaskTint)) (at + LayerDelay)

    [<Literal>]
    let HeldInUse = 32

    [<Literal>]
    let HeldStarted = 73

    let hasNoSprite (state: PpuState) (scanline: int) : bool =
        System.Object.ReferenceEquals(state.OamIndexFor, state.Oam)
        && FastArray.itemUnchecked scanline state.OamNearby = 0uy
        && state.OamAddr = 0uy
        && FastArray.itemUnchecked HeldInUse state.SprHeld = 0uy
        && FastArray.itemUnchecked HeldStarted state.SprHeld = 0uy

    let maskAt (state: PpuState) (px: int) : byte =
        if px < state.TintedTo then
            state.TintLine.[px]
        else
            state.Mask

    let shows (mask: byte) (layer: byte) (leftClip: byte) (px: int) : bool =
        mask &&& layer <> 0uy && (px >= 8 || mask &&& leftClip <> 0uy)

    let clearOamAddrInFetch (state: PpuState) : unit =
        if state.Cycle >= 257 && state.Cycle <= 320 && isRendering state then
            state.OamAddr <- 0uy

    let softReset (state: PpuState) : PpuState =
        state.Ctrl <- 0uy
        state.Mask <- 0uy
        state.T <- 0us
        state.X <- 0uy
        state.W <- false
        state.ScrollX <- 0uy
        state.ScrollY <- 0uy
        state.ReadBuf <- 0uy
        state.FrameCount <- state.FrameCount - (state.FrameCount &&& 1UL)
        state
