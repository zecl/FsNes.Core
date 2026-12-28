namespace FsNes.Core.Mapper

type Namco163AudioFull =
    { SoundRam: byte[]
      SoundAddr: byte
      AutoInc: bool
      UpdateChannel: int
      UpdateTimer: int
      ChannelOut: int[]
      SoundDisable: bool }

type Namco163Audio() =

    let soundRam = Array.zeroCreate<byte> 128
    let channelOut = Array.zeroCreate<int> 8
    let mutable soundAddr = 0
    let mutable autoInc = false
    let mutable updateChannel = 7
    let mutable updateTimer = 15
    let mutable soundDisable = false
    let mutable cachedLevel = 0

    let recomputeLevel () =
        let count = 1 + ((int soundRam.[0x7F] >>> 4) &&& 0x07)
        let firstCh = 8 - count
        let mutable sum = 0

        for c in firstCh..7 do
            sum <- sum + channelOut.[c]

        cachedLevel <- int (System.Math.Round(float sum / float count))

    let updateOneChannel () =
        let count = 1 + ((int soundRam.[0x7F] >>> 4) &&& 0x07)
        let firstCh = 8 - count

        if updateChannel < firstCh || updateChannel > 7 then
            updateChannel <- 7

        let i = updateChannel
        let b = 0x40 + i * 8

        let freq =
            ((int soundRam.[b + 4] &&& 0x03) <<< 16)
            ||| (int soundRam.[b + 2] <<< 8)
            ||| int soundRam.[b + 0]

        let phase =
            (int soundRam.[b + 5] <<< 16)
            ||| (int soundRam.[b + 3] <<< 8)
            ||| int soundRam.[b + 1]

        let length = 256 - (int soundRam.[b + 4] &&& 0xFC)
        let offset = int soundRam.[b + 6]
        let vol = int soundRam.[b + 7] &&& 0x0F

        let modulus = length <<< 16
        let newPhase = (phase + freq) % modulus

        let sampleAddr = ((newPhase >>> 16) + offset) &&& 0xFF
        let sample = (int soundRam.[sampleAddr >>> 1] >>> ((sampleAddr &&& 1) * 4)) &&& 0x0F
        channelOut.[i] <- (sample - 8) * vol

        soundRam.[b + 1] <- byte (newPhase &&& 0xFF)
        soundRam.[b + 3] <- byte ((newPhase >>> 8) &&& 0xFF)
        soundRam.[b + 5] <- byte ((newPhase >>> 16) &&& 0xFF)

        updateChannel <- if i <= firstCh then 7 else i - 1

        recomputeLevel ()

    member _.SetAddr(value: byte) =
        autoInc <- value &&& 0x80uy <> 0uy
        soundAddr <- int value &&& 0x7F

    member private _.AdvanceAddr() =
        if autoInc && soundAddr < 0x7F then
            soundAddr <- soundAddr + 1

    member this.WriteData(value: byte) =
        soundRam.[soundAddr] <- value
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
            updateTimer <- 15
            updateOneChannel ()

    member _.Level: int = if soundDisable then 0 else cachedLevel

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
        recomputeLevel ()
