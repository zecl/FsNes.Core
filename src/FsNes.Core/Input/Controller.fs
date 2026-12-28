namespace FsNes.Core.Input

type ControllerState =
    { Buttons: byte
      Strobe: bool
      ShiftIndex: int }

module Controller =

    let initial: ControllerState =
        { Buttons = 0uy
          Strobe = false
          ShiftIndex = 0 }

    let setButtons (state: ControllerState) (buttons: byte) : ControllerState = { state with Buttons = buttons }

    let writeStrobe (state: ControllerState) (value: byte) : ControllerState =
        let strobe = value &&& 1uy <> 0uy

        if strobe then
            { state with
                Strobe = true
                ShiftIndex = 0 }
        else
            { state with Strobe = false }

    let read (state: ControllerState) : ControllerState * byte =
        if state.Strobe then
            (state, state.Buttons &&& 1uy)
        else
            let bit =
                if state.ShiftIndex < 8 then
                    (state.Buttons >>> state.ShiftIndex) &&& 1uy
                else
                    1uy

            ({ state with
                ShiftIndex = min 8 (state.ShiftIndex + 1) },
             bit)
