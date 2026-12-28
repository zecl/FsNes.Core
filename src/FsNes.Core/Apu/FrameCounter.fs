namespace FsNes.Core.Apu

module FrameCounter =

    type ClockEvent =
        { Quarter: bool; Half: bool; Irq: bool }

    let noEvent =
        { Quarter = false
          Half = false
          Irq = false }

    let private quarterOnly =
        { Quarter = true
          Half = false
          Irq = false }

    let private quarterHalf =
        { Quarter = true
          Half = true
          Irq = false }

    let private irqOnly =
        { Quarter = false
          Half = false
          Irq = true }

    let private quarterHalfIrq =
        { Quarter = true
          Half = true
          Irq = true }

    type State =
        { mutable Mode5Step: bool
          mutable IrqInhibit: bool
          mutable Cycle: int
          mutable ResetDelay: int }

    let initial () : State =
        { Mode5Step = false
          IrqInhibit = false
          Cycle = 0
          ResetDelay = 0 }


    [<Literal>]
    let Period4 = 29830

    [<Literal>]
    let Period5 = 37282

    let private stepStarts4 = [| 7457; 14913; 22371 |]
    let private stepStarts5 = [| 7457; 14913; 22371; 29829 |]

    let period (mode5Step: bool) : int = if mode5Step then Period5 else Period4

    let stepCount (mode5Step: bool) : int = if mode5Step then 5 else 4

    let currentStep (s: State) : int =
        let starts = if s.Mode5Step then stepStarts5 else stepStarts4
        starts |> Array.filter (fun b -> b <= s.Cycle) |> Array.length

    let write (state: State) (value: byte) (evenCycle: bool) : State =
        let delay = if evenCycle then 4 else 3

        state.Mode5Step <- value &&& 0x80uy <> 0uy
        state.IrqInhibit <- value &&& 0x40uy <> 0uy
        state.ResetDelay <- delay
        state

    let halfNext (state: State) : bool =
        let c = state.Cycle + 1

        state.ResetDelay = 0
        && (c = 14913 || c = (if state.Mode5Step then 37281 else 29829))

    let tick (state: State) : ClockEvent =
        if state.ResetDelay > 0 then
            let d = state.ResetDelay - 1

            if d = 0 then
                state.ResetDelay <- 0
                state.Cycle <- 0
                noEvent
            else
                state.ResetDelay <- d
                noEvent
        else

            let c = state.Cycle + 1

            if not state.Mode5Step then
                match c with
                | 7457 ->
                    state.Cycle <- c
                    quarterOnly
                | 14913 ->
                    state.Cycle <- c
                    quarterHalf
                | 22371 ->
                    state.Cycle <- c
                    quarterOnly
                | 29828 ->
                    state.Cycle <- c
                    irqOnly
                | 29829 ->
                    state.Cycle <- c
                    quarterHalfIrq
                | 29830 ->
                    state.Cycle <- 0
                    irqOnly
                | _ ->
                    state.Cycle <- c
                    noEvent
            else
                match c with
                | 7457 ->
                    state.Cycle <- c
                    quarterOnly
                | 14913 ->
                    state.Cycle <- c
                    quarterHalf
                | 22371 ->
                    state.Cycle <- c
                    quarterOnly
                | 37281 ->
                    state.Cycle <- c
                    quarterHalf
                | 37282 ->
                    state.Cycle <- 0
                    noEvent
                | _ ->
                    state.Cycle <- c
                    noEvent
