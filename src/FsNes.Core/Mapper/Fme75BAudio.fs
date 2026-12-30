namespace FsNes.Core.Mapper

[<Struct>]
type Sunsoft5BTone = { Counter: int; High: bool }

type Fme75BAudioFull =
    { Registers: byte[]
      Select: int
      WritesEnabled: bool
      Prescaler: int
      Tones: Sunsoft5BTone[] }

module Sunsoft5BTone =
    let initial: Sunsoft5BTone = { Counter = 0; High = true }

    let clock (period: int) (t: Sunsoft5BTone) : Sunsoft5BTone =
        let counter = t.Counter + 1

        if counter >= period then
            { Counter = 0; High = not t.High }
        else
            { t with Counter = counter }

module Sunsoft5BDac =
    let levels: int[] =
        [| 0
           0
           1
           1
           2
           2
           2
           3
           3
           4
           5
           6
           7
           8
           9
           11
           13
           16
           19
           22
           26
           31
           37
           44
           53
           63
           75
           89
           105
           125
           149
           177 |]

type Fme75BAudio() =
    let WaveLength = 4

    let EnvelopeRest = 32

    let registers = Array.zeroCreate<byte> 16
    let mutable select = 0
    let mutable writesEnabled = true
    let mutable prescaler = 0
    let mutable level = 0
    let mutable noiseCounter = 0
    let mutable noise = 1
    let mutable envelopeCounter = 0
    let mutable envelopeAt = EnvelopeRest
    let tones = Array.create 3 Sunsoft5BTone.initial

    let period ch =
        int registers.[ch * 2] ||| ((int registers.[ch * 2 + 1] &&& 0x0F) <<< 8)

    let toneMuted ch = (int registers.[7] >>> ch) &&& 1 = 1

    let noiseMuted ch =
        (int registers.[7] >>> (ch + 3)) &&& 1 = 1

    let volume ch = int registers.[8 + ch] &&& 0x1F


    let clockNoise () =
        noiseCounter <- noiseCounter + 1

        if noiseCounter >= 2 * max 1 (int registers.[6] &&& 0x1F) then
            noiseCounter <- 0
            noise <- (noise >>> 1) ||| (((noise ^^^ (noise >>> 3)) &&& 1) <<< 16)

    let envelopeStops () =
        let shape = int registers.[13]
        shape &&& 8 = 0 || shape &&& 1 <> 0

    let clockEnvelope () =
        envelopeCounter <- envelopeCounter + 1

        if envelopeCounter >= max 1 (int registers.[11] ||| (int registers.[12] <<< 8)) then
            envelopeCounter <- 0
            envelopeAt <- (envelopeAt + 1) &&& 63

    let envelope () =
        let shape = int registers.[13]
        let rises = shape &&& 4 <> 0
        let turns = shape &&& 2 <> 0

        if envelopeAt < 32 then
            if rises then envelopeAt else 31 - envelopeAt
        elif shape &&& 8 = 0 then
            0
        elif shape &&& 1 <> 0 then
            if rises <> turns then 31 else 0
        elif rises <> turns then
            envelopeAt - 32
        else
            63 - envelopeAt

    let strength ch =
        let v = volume ch
        if v >= 16 then envelope () else v * 2 + 1

    let mix () =
        let mutable sum = 0

        for ch in 0..2 do
            if (toneMuted ch || tones.[ch].High) && (noiseMuted ch || noise &&& 1 = 1) then
                sum <- sum + Sunsoft5BDac.levels.[strength ch]

        level <- sum

    let pass (ticks: int) =
        let mutable k = ticks

        for ch in 0..2 do
            let p = max 1 (period ch)
            let t = tones.[ch]
            let first = max 1 (p - t.Counter)

            tones.[ch] <-
                if k < first then
                    { t with Counter = t.Counter + k }
                else
                    let rest = k - first
                    let flips = 1 + rest / p

                    { Counter = rest % p
                      High = if flips &&& 1 = 1 then not t.High else t.High }

        let np = 2 * max 1 (int registers.[6] &&& 0x1F)
        let firstNoise = max 1 (np - noiseCounter)

        if k < firstNoise then
            noiseCounter <- noiseCounter + k
        else
            let rest = k - firstNoise

            for _ in 0 .. rest / np do
                noise <- (noise >>> 1) ||| (((noise ^^^ (noise >>> 3)) &&& 1) <<< 16)

            noiseCounter <- rest % np

        let ep = max 1 (int registers.[11] ||| (int registers.[12] <<< 8))

        while k > 0 && (envelopeAt < EnvelopeRest || not (envelopeStops ())) do
            let d = max 1 (ep - envelopeCounter)

            if k < d then
                envelopeCounter <- envelopeCounter + k
                k <- 0
            else
                k <- k - d
                envelopeCounter <- 0
                envelopeAt <- (envelopeAt + 1) &&& 63

    let quietTicks () =
        let mutable quiet = 1 <<< 30
        let mutable noiseHeard = false
        let mutable envelopeHeard = false

        for ch in 0..2 do
            let v = volume ch

            if v <> 0 then
                if not (toneMuted ch) then
                    quiet <- min quiet (max 1 (period ch) - tones.[ch].Counter)

                noiseHeard <- noiseHeard || not (noiseMuted ch)
                envelopeHeard <- envelopeHeard || v >= 16

        if noiseHeard then
            quiet <- min quiet (2 * max 1 (int registers.[6] &&& 0x1F) - noiseCounter)

        if envelopeHeard && (envelopeAt < EnvelopeRest || not (envelopeStops ())) then
            quiet <- min quiet (max 1 (int registers.[11] ||| (int registers.[12] <<< 8)) - envelopeCounter)

        max 1 quiet

    member _.Write(addr: uint16, value: byte) =
        match int addr &&& 0xE000 with
        | 0xC000 ->
            select <- int value &&& 0x0F
            writesEnabled <- int value &&& 0xF0 = 0
        | 0xE000 when writesEnabled ->
            registers.[select] <- value

            if select = 13 then
                envelopeCounter <- 0
                envelopeAt <- 0

            mix ()
        | _ -> ()

    member _.TickCpuCycle() =
        prescaler <- prescaler + 1

        if prescaler = 16 then
            prescaler <- 0

            for ch in 0..2 do
                tones.[ch] <- Sunsoft5BTone.clock (period ch) tones.[ch]

            clockNoise ()

            if envelopeAt < EnvelopeRest || not (envelopeStops ()) then
                clockEnvelope ()

            mix ()

    member _.Advance(cycles: int) =
        let total = prescaler + cycles
        prescaler <- total % 16

        if total >= 16 then
            pass (total / 16)
            mix ()

    member _.AdvanceThrough(cycles: int, volume: int, marks: int[], from: int, upto: int) : unit =
        let mutable passed = 0
        let mutable next = quietTicks ()

        for i in from .. upto - 1 do
            let ticks = (prescaler + marks.[i]) / 16

            if ticks >= next then
                pass (ticks - passed)
                mix ()
                passed <- ticks
                next <- ticks + quietTicks ()

            marks.[i] <- level * volume

        let total = prescaler + cycles
        prescaler <- total % 16

        if total / 16 > passed then
            pass (total / 16 - passed)

            if total / 16 >= next then
                mix ()

    member _.Level: int = level

    member _.FullSnapshot() : Fme75BAudioFull =
        { Registers = Array.copy registers
          Select = select
          WritesEnabled = writesEnabled
          Prescaler = prescaler
          Tones = Array.copy tones }

    member _.Restore(f: Fme75BAudioFull) =
        System.Array.Copy(f.Registers, registers, min f.Registers.Length 16)
        select <- f.Select &&& 0x0F
        writesEnabled <- f.WritesEnabled
        prescaler <- f.Prescaler % 16
        System.Array.Copy(f.Tones, tones, min f.Tones.Length 3)
        mix ()

    member _.Wave() : int[] =
        if
            noiseCounter = 0
            && noise = 1
            && envelopeCounter = 0
            && envelopeAt = EnvelopeRest
        then
            Array.empty
        else
            [| noiseCounter; noise; envelopeCounter; envelopeAt |]

    member _.RestoreWave(kept: int[]) =
        let w =
            if not (isNull (box kept)) && kept.Length = WaveLength then
                kept
            else
                [| 0; 1; 0; EnvelopeRest |]

        noiseCounter <- w.[0] &&& 63
        noise <- max 1 (w.[1] &&& 0x1FFFF)
        envelopeCounter <- w.[2] &&& 0xFFFF
        envelopeAt <- w.[3] &&& 63
        mix ()
