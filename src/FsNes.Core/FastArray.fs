namespace FsNes.Core

module FastArray =

    [<Fable.Core.Emit("$1[$0]")>]
    let itemUnchecked (i: int) (a: 'T[]) : 'T = a.[i]

    [<Fable.Core.Emit("$2[$0] = $1")>]
    let setUnchecked (i: int) (v: 'T) (a: 'T[]) : unit = a.[i] <- v

    let inline fillBytes (a: byte[]) (at: int) (count: int) (v: byte) : unit =
#if FABLE_COMPILER
        Array.fill a at count v
#else
        System.Array.Fill(a, v, at, count)
#endif
