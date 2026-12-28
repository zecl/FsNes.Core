namespace FsNes.Core.Input

type OekaTabletState =
    { X: int
      Y: int
      Touch: bool
      Click: bool
      Strobe: bool
      Advance: bool
      Report: int
      BitsSent: int
      Attached: bool }

module OekaTablet =

    [<Literal>]
    let ReportBits = 18

    let initial: OekaTabletState =
        { X = 0
          Y = 0
          Touch = false
          Click = false
          Strobe = false
          Advance = false
          Report = 0
          BitsSent = 0
          Attached = false }

    let attached: OekaTabletState = { initial with Attached = true }

    let setInput (x: int) (y: int) (touch: bool) (click: bool) (s: OekaTabletState) : OekaTabletState =
        { s with
            X = max 0 (min 255 x)
            Y = max 0 (min 239 y)
            Touch = touch
            Click = click }

    let tabletX (screenX: int) : int = screenX * 240 / 256

    let tabletY (screenY: int) : int = screenY * 256 / 240

    let report (s: OekaTabletState) : int =
        let flag b = if b then 1 else 0

        (tabletX s.X <<< 10)
        ||| (tabletY s.Y <<< 2)
        ||| (flag s.Touch <<< 1)
        ||| flag s.Click

    let writeControl (value: byte) (s: OekaTabletState) : OekaTabletState =
        if not s.Attached then
            s
        else
            let strobe = value &&& 0x01uy <> 0uy
            let advance = value &&& 0x02uy <> 0uy

            if not strobe then
                { s with
                    Strobe = false
                    Advance = advance
                    Report = report s
                    BitsSent = 0 }
            else
                let risingAdvance = advance && not s.Advance

                { s with
                    Strobe = true
                    Advance = advance
                    BitsSent = if risingAdvance then s.BitsSent + 1 else s.BitsSent }

    let private currentBit (s: OekaTabletState) : int =
        if s.BitsSent >= 1 && s.BitsSent <= ReportBits then
            (s.Report >>> (ReportBits - s.BitsSent)) &&& 1
        else
            0

    let readBits (s: OekaTabletState) : byte =
        if not s.Attached || not s.Strobe then
            0uy
        else
            let data = if currentBit s = 0 then 0x08uy else 0uy
            let ready = if s.Advance then 0uy else 0x04uy
            data ||| ready
