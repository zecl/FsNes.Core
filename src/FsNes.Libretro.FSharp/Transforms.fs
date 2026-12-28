namespace FsNes.Libretro.FSharp

module Transforms =
    let argbToXrgb8888 (src: uint32[]) (dst: uint32[]) : unit =
        for i in 0 .. src.Length - 1 do
            dst[i] <- src[i] &&& 0x00FFFFFFu

    // dst は呼び側が使い回す。長さが足りないときだけ作り直して返す。
    let monoToStereoInto (mono: int16[]) (dst: int16[]) : int16[] =
        let dst =
            if dst.Length < mono.Length * 2 then
                Array.zeroCreate (mono.Length * 2)
            else
                dst

        for i in 0 .. mono.Length - 1 do
            dst[2 * i] <- mono[i]
            dst[2 * i + 1] <- mono[i]

        dst

    let packButtons a b select start up down left right : byte =
        let bit (on: bool) (n: int) = if on then 1uy <<< n else 0uy

        bit a 0
        ||| bit b 1
        ||| bit select 2
        ||| bit start 3
        ||| bit up 4
        ||| bit down 5
        ||| bit left 6
        ||| bit right 7
