namespace FsNes.Core.Apu

module Mixer =

    let pulseOut (p1: int) (p2: int) : float =
        let sum = p1 + p2

        if sum <= 0 then
            0.0
        else
            95.88 * float sum / (8128.0 + 100.0 * float sum)

    let tndOut (t: int) (n: int) (d: int) : float =
        if t <= 0 && n <= 0 && d <= 0 then
            0.0
        else
            let s =
                float t * (1.0 / 8227.0) + float n * (1.0 / 12241.0) + float d * (1.0 / 22638.0)

            159.79 * s / (1.0 + 100.0 * s)

    let mix (p1: int) (p2: int) (t: int) (n: int) (d: int) : float = pulseOut p1 p2 + tndOut t n d

    [<Literal>]
    let private LevelScale = 16777216.0

    let private toLevel (v: float) : int = int (v * LevelScale + 0.5)

    let private pulseLevels: int[] = Array.init 31 (fun sum -> toLevel (pulseOut sum 0))

    let private tndLevels: int[] =
        Array.init 0x8000 (fun i -> toLevel (tndOut ((i >>> 4) &&& 15) (i &&& 15) (i >>> 8)))

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let pulseLevel (sum: int) : int =
        FsNes.Core.FastArray.itemUnchecked sum pulseLevels

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let tndLevel (t: int) (n: int) (d: int) : int =
        FsNes.Core.FastArray.itemUnchecked ((d <<< 8) ||| (t <<< 4) ||| n) tndLevels

    let average (levels: int) (cycles: int) : float =
        float levels / (LevelScale * float cycles)

    let pcmScale (cycles: int) : float = 32767.0 / (LevelScale * float cycles)

    let inline pcmSample (sum: int) (scale: float) : int16 =
#if FABLE_COMPILER
        int16 (float sum * scale)
#else
        int16 (System.Double.ConvertToIntegerNative<int>(float sum * scale))
#endif
