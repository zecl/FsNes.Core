namespace FsNes.Core.Input

type MicrophoneState = { Attached: bool; Held: bool }

module Microphone =

    let initial: MicrophoneState = { Attached = true; Held = false }

    [<Literal>]
    let HalfWaveDots = 12969u

    let read4016 (dots: uint32) (s: MicrophoneState) : byte =
        if s.Attached && s.Held && dots % (2u * HalfWaveDots) < HalfWaveDots then
            0x04uy
        else
            0uy
