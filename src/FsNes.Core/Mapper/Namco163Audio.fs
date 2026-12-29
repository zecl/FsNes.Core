namespace FsNes.Core.Mapper

type Namco163AudioFull =
    { SoundRam: byte[]
      SoundAddr: byte
      AutoInc: bool
      UpdateChannel: int
      UpdateTimer: int
      ChannelOut: int[]
      SoundDisable: bool }

module private Namco163Timing =
    [<Literal>]
    let UpdateCycles = 15

type private Namco163Channel() =
    member val Freq = 0 with get, set
    member val Phase = 0 with get, set
    member val Modulus = 0 with get, set
    member val Offset = 0 with get, set
    member val Volume = 0 with get, set

type Namco163Audio() =

    let soundRam = Array.zeroCreate<byte> 128
    let channelOut = Array.zeroCreate<int> 8
    let mutable soundAddr = 0
    let mutable autoInc = false
    let mutable updateChannel = 7
    let mutable updateTimer = Namco163Timing.UpdateCycles
    let mutable soundDisable = false
    let mutable cachedLevel = 0
    let mutable levelFrom = 7
    let mutable levelStale = false
    let mutable levelSum = 0
    let mutable firstCh = 7
    let channels = Array.init 8 (fun _ -> Namco163Channel())

    let decode (i: int) : unit =
        let c = channels.[i]
        let b = 0x40 + i * 8

        c.Freq <-
            ((int soundRam.[b + 4] &&& 0x03) <<< 16)
            ||| (int soundRam.[b + 2] <<< 8)
            ||| int soundRam.[b + 0]

        c.Phase <-
            (int soundRam.[b + 5] <<< 16)
            ||| (int soundRam.[b + 3] <<< 8)
            ||| int soundRam.[b + 1]

        c.Modulus <- (256 - (int soundRam.[b + 4] &&& 0xFC)) <<< 16
        c.Offset <- int soundRam.[b + 6]
        c.Volume <- int soundRam.[b + 7] &&& 0x0F

        if i = 7 then
            firstCh <- 7 - ((int soundRam.[0x7F] >>> 4) &&& 0x07)

    let sumFrom (first: int) : int =
        let mutable sum = 0

        for c in first..7 do
            sum <- sum + channelOut.[c]

        sum

    do
        for i in 0..7 do
            decode i

    let level () =
        if levelStale then
            levelStale <- false
            cachedLevel <- int (System.Math.Round(float levelSum / float (8 - levelFrom)))

        cachedLevel

    let updateOneChannel () =
        if updateChannel < firstCh || updateChannel > 7 then
            updateChannel <- 7

        let i = updateChannel
        let c = channels.[i]
        let next = c.Phase + c.Freq
        let phase = if next < c.Modulus then next else next % c.Modulus
        let sampleAddr = ((phase >>> 16) + c.Offset) &&& 0xFF
        let sample = (int soundRam.[sampleAddr >>> 1] >>> ((sampleAddr &&& 1) * 4)) &&& 0x0F
        let out = (sample - 8) * c.Volume
        let before = channelOut.[i]
        channelOut.[i] <- out
        c.Phase <- phase

        let b = 0x40 + i * 8
        soundRam.[b + 1] <- byte (phase &&& 0xFF)
        soundRam.[b + 3] <- byte ((phase >>> 8) &&& 0xFF)
        soundRam.[b + 5] <- byte ((phase >>> 16) &&& 0xFF)

        updateChannel <- if i <= firstCh then 7 else i - 1

        if levelFrom <> firstCh then
            levelFrom <- firstCh
            levelSum <- sumFrom firstCh
            levelStale <- true
        elif out <> before then
            levelSum <- levelSum + out - before
            levelStale <- true

    member _.SetAddr(value: byte) =
        autoInc <- value &&& 0x80uy <> 0uy
        soundAddr <- int value &&& 0x7F

    member private _.AdvanceAddr() =
        if autoInc && soundAddr < 0x7F then
            soundAddr <- soundAddr + 1

    member this.WriteData(value: byte) =
        soundRam.[soundAddr] <- value

        if soundAddr >= 0x40 then
            decode ((soundAddr - 0x40) >>> 3)

        this.AdvanceAddr()

    member this.ReadData() : byte =
        let b = soundRam.[soundAddr]
        this.AdvanceAddr()
        b

    member _.PeekData() : byte = soundRam.[soundAddr]

    member _.SetSoundDisable(v: bool) = soundDisable <- v

    member _.TickCpuCycle() =
        updateTimer <- updateTimer - 1

        if updateTimer <= 0 then
            updateTimer <- Namco163Timing.UpdateCycles
            updateOneChannel ()

    member _.Advance(cycles: int) =
        let first = max 1 updateTimer

        if cycles < first then
            updateTimer <- updateTimer - max 0 cycles
        else
            let rest = cycles - first

            for _ in 0 .. rest / Namco163Timing.UpdateCycles do
                updateOneChannel ()

            updateTimer <- Namco163Timing.UpdateCycles - rest % Namco163Timing.UpdateCycles

    member _.AdvanceThrough(cycles: int, volume: int, marks: int[], from: int, upto: int) : unit =
        if cycles > 0 then
            let mutable at = max 1 updateTimer

            for i in from..upto do
                let mark = if i < upto then marks.[i] else cycles

                while at <= mark do
                    updateOneChannel ()
                    at <- at + Namco163Timing.UpdateCycles

                if i < upto then
                    marks.[i] <- if soundDisable then 0 else level () * volume

            updateTimer <- at - cycles

    member _.Level: int = if soundDisable then 0 else level ()

    member _.FullSnapshot() : Namco163AudioFull =
        { SoundRam = Array.copy soundRam
          SoundAddr = byte soundAddr
          AutoInc = autoInc
          UpdateChannel = updateChannel
          UpdateTimer = updateTimer
          ChannelOut = Array.copy channelOut
          SoundDisable = soundDisable }

    member _.Restore(f: Namco163AudioFull) =
        System.Array.Copy(f.SoundRam, soundRam, min f.SoundRam.Length 128)
        System.Array.Copy(f.ChannelOut, channelOut, min f.ChannelOut.Length 8)
        soundAddr <- int f.SoundAddr
        autoInc <- f.AutoInc
        updateChannel <- f.UpdateChannel
        updateTimer <- f.UpdateTimer
        soundDisable <- f.SoundDisable

        for i in 0..7 do
            decode i

        levelFrom <- firstCh
        levelSum <- sumFrom firstCh
        levelStale <- true
