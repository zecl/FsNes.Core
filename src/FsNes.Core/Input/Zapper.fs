namespace FsNes.Core.Input

type ZapperState =
    { X: int
      Y: int
      Trigger: bool
      Attached: bool }

module Zapper =

    let initial: ZapperState =
        { X = 0
          Y = 0
          Trigger = false
          Attached = false }

    let attached: ZapperState = { initial with Attached = true }

    [<Literal>]
    let WhiteLines = 26

    [<Literal>]
    let LightGrayLines = 24

    [<Literal>]
    let DarkGrayLines = 19

    [<Literal>]
    let WhiteLuma = 213

    [<Literal>]
    let LightGrayLuma = 134

    [<Literal>]
    let DarkGrayLuma = 49

    [<Literal>]
    let LineDrawnCycle = 256

    let setInput (x: int) (y: int) (trigger: bool) (s: ZapperState) : ZapperState =
        { s with
            X = max 0 (min 255 x)
            Y = max 0 (min 239 y)
            Trigger = trigger }

    let luma (pixel: uint32) : int =
        let a = int ((pixel >>> 16) &&& 0xFFu)
        let b = int ((pixel >>> 8) &&& 0xFFu)
        let c = int (pixel &&& 0xFFu)
        (a + b + c) / 3

    let litLines (pixel: uint32) : int =
        let l = luma pixel

        if l >= WhiteLuma then WhiteLines
        elif l >= LightGrayLuma then LightGrayLines
        elif l >= DarkGrayLuma then DarkGrayLines
        else 0

    let seesLight (frame: uint32[]) (scanline: int) (cycle: int) (s: ZapperState) : bool =
        let beamPassed = scanline > s.Y || (scanline = s.Y && cycle >= LineDrawnCycle)

        s.Attached && beamPassed && scanline - s.Y < litLines frame.[s.Y * 256 + s.X]

    let readBits (light: bool) (s: ZapperState) : byte =
        if not s.Attached then
            0uy
        else
            (if s.Trigger then 0x10uy else 0uy) ||| (if light then 0uy else 0x08uy)
