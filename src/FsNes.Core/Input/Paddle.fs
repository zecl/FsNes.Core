namespace FsNes.Core.Input

type PaddleKind =
    | NesPort2
    | FamicomExpansion
    | NesPort1

type PaddleState =
    { Dial: byte
      Button: bool
      Shift: byte
      Strobe: bool
      Attached: PaddleKind option }

module Paddle =

    [<Literal>]
    let Steps = 0xA0

    [<Literal>]
    let Left = 0x4D

    [<Literal>]
    let Right = Left + Steps

    let initial: PaddleState =
        { Dial = byte ((Left + Right) / 2)
          Button = false
          Shift = byte ((Left + Right) / 2)
          Strobe = false
          Attached = None }

    let attached (kind: PaddleKind) : PaddleState = { initial with Attached = Some kind }

    let dialOf (x: int) : byte =
        let x = max 0 (min 255 x)
        byte (Left + (x * (Right - Left) + 127) / 255)

    let setInput (x: int) (button: bool) (s: PaddleState) : PaddleState =
        { s with
            Dial = dialOf x
            Button = button }

    let writeStrobe (value: byte) (s: PaddleState) : PaddleState =
        if s.Attached.IsNone then
            s
        elif value &&& 0x01uy <> 0uy then
            { s with Strobe = true; Shift = s.Dial }
        else
            { s with Strobe = false }

    let private positionBit (s: PaddleState) : byte =
        if s.Shift &&& 0x80uy <> 0uy then 0uy else 1uy

    let private shiftOut (s: PaddleState) : PaddleState =
        if s.Strobe then s else { s with Shift = s.Shift <<< 1 }

    let private nesBits (s: PaddleState) : byte =
        (if s.Button then 0x08uy else 0uy) ||| (positionBit s <<< 4)

    let read4016 (s: PaddleState) : struct (PaddleState * byte) =
        match s.Attached with
        | Some NesPort1 -> struct (shiftOut s, nesBits s)
        | Some FamicomExpansion when s.Button -> struct (s, 0x02uy)
        | _ -> struct (s, 0uy)

    let read4017 (s: PaddleState) : PaddleState * byte =
        match s.Attached with
        | Some NesPort2 -> shiftOut s, nesBits s
        | Some FamicomExpansion -> shiftOut s, positionBit s <<< 1
        | Some NesPort1
        | None -> s, 0uy
