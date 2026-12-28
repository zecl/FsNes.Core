namespace FsNes.Core.Apu

type AudibleMask =
    { Pulse1: bool
      Pulse2: bool
      Triangle: bool
      Noise: bool
      Dmc: bool }

module AudibleMask =

    let allOn: AudibleMask =
        { Pulse1 = true
          Pulse2 = true
          Triangle = true
          Noise = true
          Dmc = true }

    let solo (ch: int) : AudibleMask =
        match ch with
        | 0 ->
            { allOn with
                Pulse2 = false
                Triangle = false
                Noise = false
                Dmc = false }
        | 1 ->
            { allOn with
                Pulse1 = false
                Triangle = false
                Noise = false
                Dmc = false }
        | 2 ->
            { allOn with
                Pulse1 = false
                Pulse2 = false
                Noise = false
                Dmc = false }
        | 3 ->
            { allOn with
                Pulse1 = false
                Pulse2 = false
                Triangle = false
                Dmc = false }
        | 4 ->
            { allOn with
                Pulse1 = false
                Pulse2 = false
                Triangle = false
                Noise = false }
        | _ -> allOn

    let toggle (ch: int) (mask: AudibleMask) : AudibleMask =
        match ch with
        | 0 -> { mask with Pulse1 = not mask.Pulse1 }
        | 1 -> { mask with Pulse2 = not mask.Pulse2 }
        | 2 ->
            { mask with
                Triangle = not mask.Triangle }
        | 3 -> { mask with Noise = not mask.Noise }
        | 4 -> { mask with Dmc = not mask.Dmc }
        | _ -> mask

    let isAudible (ch: int) (mask: AudibleMask) : bool =
        match ch with
        | 0 -> mask.Pulse1
        | 1 -> mask.Pulse2
        | 2 -> mask.Triangle
        | 3 -> mask.Noise
        | 4 -> mask.Dmc
        | _ -> true

    let allAudible (mask: AudibleMask) : bool =
        mask.Pulse1 && mask.Pulse2 && mask.Triangle && mask.Noise && mask.Dmc

    let toggleAll (mask: AudibleMask) : AudibleMask =
        if allAudible mask then
            { Pulse1 = false
              Pulse2 = false
              Triangle = false
              Noise = false
              Dmc = false }
        else
            allOn

    let maskedMix (mask: AudibleMask) (p1: int) (p2: int) (t: int) (n: int) (d: int) : float =
        Mixer.mix
            (if mask.Pulse1 then p1 else 0)
            (if mask.Pulse2 then p2 else 0)
            (if mask.Triangle then t else 0)
            (if mask.Noise then n else 0)
            (if mask.Dmc then d else 0)

[<NoComparison; NoEquality>]
type ApuState =
    { mutable FrameCounter: FrameCounter.State
      mutable Pulse1: PulseChannel.State
      mutable Pulse2: PulseChannel.State
      mutable Triangle: TriangleChannel.State
      mutable Noise: NoiseChannel.State
      mutable Dmc: DmcChannel.State
      mutable EvenCycle: bool
      mutable FrameIrq: bool
      mutable FrameIrqClear: bool
      mutable SampleAcc: int
      mutable SumMix: int
      mutable SumPulse1: int
      mutable SumPulse2: int
      mutable SumTriangle: int
      mutable SumNoise: int
      mutable SumDmc: int
      mutable SumCycles: int
      PcmBuffer: int16[]
      mutable PcmWrite: int
      mutable PcmCount: int
      mutable AudibleMask: AudibleMask
      mutable StemBuffer: int16[]
      mutable StemsOn: bool
      SampleBins: int[]
      SampleSteps: int[]
      SampleEnds: int[]
      mutable ExpansionLevels: int[]
      mutable ExpansionCount: int
      mutable ExpansionRead: int
      mutable ExpansionAcc: int }
