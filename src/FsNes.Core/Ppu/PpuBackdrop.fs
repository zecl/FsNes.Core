namespace FsNes.Core.Ppu

module PpuBackdrop =

    [<Literal>]
    let private Delay = 2

    let private renders (mask: byte) : bool =
        mask &&& (PpuState.MaskBgEnable ||| PpuState.MaskSprEnable) <> 0uy

    let index (state: PpuState) (bus: PpuBus) : byte =
        let v = state.V &&& 0x3FFFus

        let address =
            if v >= 0x3F00us && not (renders state.Mask) then
                v
            else
                0x3F00us

        bus.Read address &&& 0x3Fuy

    let private keep (state: PpuState) (bus: PpuBus) : unit =
        if state.Scanline < 240 && state.Cycle < 256 then
            let upTo = state.Cycle - Delay

            if upTo > state.BackdropTo then
                let shown = index state bus

                for px in state.BackdropTo .. upTo - 1 do
                    state.BackdropLine.[px] <- shown

                state.BackdropTo <- upTo

    let beforeAddressChange (state: PpuState) (bus: PpuBus) : unit =
        if not (renders state.Mask) then
            keep state bus

    let beforeMaskChange (state: PpuState) (bus: PpuBus) (next: byte) : unit =
        if renders state.Mask <> renders next then
            keep state bus
