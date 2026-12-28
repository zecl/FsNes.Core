namespace FsNes.Core.Mapper

type Mmc5Runtime() =

    let exram = Array.zeroCreate<byte> 1024

    let mutable multA = 0uy
    let mutable multB = 0uy

    let audio = Mmc5Audio()

    member _.Audio: Mmc5Audio = audio

    member _.ReadExRam(off: int) : byte = exram.[off &&& 0x3FF]

    member _.WriteExRam(off: int, value: byte) : unit = exram.[off &&& 0x3FF] <- value

    member _.SetMultiplicand(value: byte) : unit = multA <- value

    member _.SetMultiplier(value: byte) : unit = multB <- value

    member _.ProductLow: byte = byte (int multA * int multB &&& 0xFF)

    member _.ProductHigh: byte = byte ((int multA * int multB >>> 8) &&& 0xFF)

    member _.ExRamBuffer: byte[] = exram

    member _.SnapshotExRam() : byte[] = Array.copy exram

    member _.LoadExRam(src: byte[]) : unit =
        Array.blit src 0 exram 0 (min src.Length exram.Length)

    member _.MultA = multA
    member _.MultB = multB

    member _.RestoreMult(a: byte, b: byte) : unit =
        multA <- a
        multB <- b
