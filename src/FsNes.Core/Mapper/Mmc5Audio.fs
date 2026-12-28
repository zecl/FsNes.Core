namespace FsNes.Core.Mapper

open FsNes.Core.Apu

type Mmc5Audio() =

    let QuarterPeriod = 7457

    let PulseFields = 12

    let SavedLength = 31

    let pulse1 = PulseChannel.initial true
    let pulse2 = PulseChannel.initial false
    let mutable running = false
    let mutable odd = false
    let mutable quarter = 0
    let mutable pcm = 0
    let mutable readMode = false
    let mutable irqEnabled = false
    let mutable irqTrip = false

    let clock (p: PulseChannel.State) =
        p |> PulseChannel.clockEnvelope |> PulseChannel.clockLength |> ignore

    let saved (p: PulseChannel.State) : int[] =
        let bit b = if b then 1 else 0

        [| p.Duty
           bit p.LengthHalt
           bit p.ConstantVolume
           p.Volume
           p.TimerPeriod
           p.TimerValue
           p.DutyStep
           p.LengthCounter
           bit p.EnvelopeStart
           p.EnvelopeDivider
           p.EnvelopeDecay
           bit p.Enabled |]

    let restorePulse (p: PulseChannel.State) (at: int) (f: int[]) =
        p.Duty <- f.[at] &&& 3
        p.LengthHalt <- f.[at + 1] <> 0
        p.ConstantVolume <- f.[at + 2] <> 0
        p.Volume <- f.[at + 3] &&& 15
        p.TimerPeriod <- f.[at + 4] &&& 0x7FF
        p.TimerValue <- f.[at + 5] &&& 0x7FF
        p.DutyStep <- f.[at + 6] &&& 7
        p.LengthCounter <- f.[at + 7] &&& 0xFF
        p.EnvelopeStart <- f.[at + 8] <> 0
        p.EnvelopeDivider <- f.[at + 9] &&& 15
        p.EnvelopeDecay <- f.[at + 10] &&& 15
        p.Enabled <- f.[at + 11] <> 0

    let advance () =
        if odd then
            PulseChannel.clockTimer pulse1 |> ignore
            PulseChannel.clockTimer pulse2 |> ignore

        odd <- not odd
        quarter <- quarter + 1

        if quarter >= QuarterPeriod then
            quarter <- 0
            clock pulse1
            clock pulse2

    let level () =
        -(PulseChannel.outputUnswept pulse1 + PulseChannel.outputUnswept pulse2)
        * ExpansionVolume.Mmc5Pulse
        - pcm * ExpansionVolume.Mmc5Pcm

    member _.Running: bool = running

    member _.Write(addr: int, value: byte) : unit =
        match addr with
        | 0x5001
        | 0x5005 -> ()
        | a when a >= 0x5000 && a <= 0x5003 -> PulseChannel.write pulse1 (a - 0x5000) value |> ignore
        | a when a >= 0x5004 && a <= 0x5007 -> PulseChannel.write pulse2 (a - 0x5004) value |> ignore
        | 0x5010 ->
            readMode <- value &&& 0x01uy <> 0uy
            irqEnabled <- value &&& 0x80uy <> 0uy
        | 0x5011 when not readMode ->
            irqTrip <- value = 0uy

            if value <> 0uy then
                pcm <- int value
                running <- true
        | 0x5015 ->
            PulseChannel.setEnabled pulse1 (value &&& 0x01uy <> 0uy) |> ignore
            PulseChannel.setEnabled pulse2 (value &&& 0x02uy <> 0uy) |> ignore

            if value &&& 0x03uy <> 0uy then
                running <- true
        | _ -> ()

    member _.Status: byte =
        (if pulse1.LengthCounter > 0 then 1uy else 0uy)
        ||| (if pulse2.LengthCounter > 0 then 2uy else 0uy)

    member _.PcmStatus: byte = if irqTrip && irqEnabled then 0x81uy else 0x01uy

    member _.IrqPending: bool = irqTrip && irqEnabled

    member _.AckIrq() : unit = irqTrip <- false

    member _.TickCpuCycle() : unit =
        if running then
            advance ()

    member _.Advance(cycles: int) : unit =
        if running then
            let mutable left = cycles

            while left > 0 do
                let seg = min left (QuarterPeriod - quarter)
                let timers = if odd then (seg + 1) / 2 else seg / 2
                PulseChannel.clockTimerMany pulse1 timers
                PulseChannel.clockTimerMany pulse2 timers

                if seg &&& 1 = 1 then
                    odd <- not odd

                quarter <- quarter + seg

                if quarter >= QuarterPeriod then
                    quarter <- 0
                    clock pulse1
                    clock pulse2

                left <- left - seg

    member _.Level: int = if running then level () else 0

    member _.Snapshot() : int[] =
        let bit b = if b then 1 else 0

        let all =
            Array.concat
                [ saved pulse1
                  saved pulse2
                  [| bit running
                     bit odd
                     quarter
                     pcm
                     bit readMode
                     bit irqEnabled
                     bit irqTrip |] ]

        if Array.forall (fun v -> v = 0) all then
            Array.empty
        else
            all

    member _.Restore(kept: int[]) : unit =
        let f =
            if not (isNull (box kept)) && kept.Length = SavedLength then
                kept
            else
                Array.zeroCreate SavedLength

        restorePulse pulse1 0 f
        restorePulse pulse2 PulseFields f
        let at = PulseFields * 2
        running <- f.[at] <> 0
        odd <- f.[at + 1] <> 0
        quarter <- max 0 (min (QuarterPeriod - 1) f.[at + 2])
        pcm <- f.[at + 3] &&& 0xFF
        readMode <- f.[at + 4] <> 0
        irqEnabled <- f.[at + 5] <> 0
        irqTrip <- f.[at + 6] <> 0
