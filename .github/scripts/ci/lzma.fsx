// LZMA と LZMA2 を広げる。.NET の標準には入っていない。広げた大きさが先に分かる書庫だけを相手にする
open System

/// out がそのまま辞書になる
type private Decoder(src: byte[], out: byte[], dictSize: uint32) =
    let fresh n = Array.create n 1024us
    let isMatch, isRep0Long = fresh 192, fresh 192
    let isRep, isRepG0, isRepG1, isRepG2 = fresh 12, fresh 12, fresh 12, fresh 12
    let slots = Array.init 4 (fun _ -> fresh 64)
    let special, align = fresh 115, fresh 16
    // 長さは、短い・中くらいの木が posState ごと、長い木が 1 本
    let lengths = Array.init 2 (fun _ -> fresh 2, fresh 128, fresh 128, fresh 256)
    let mutable literal = fresh 0
    let mutable lc = 0
    let mutable lpMask = 0
    let mutable pbMask = 0
    let mutable state = 0
    let reps = Array.zeroCreate<uint32> 4
    let mutable range = 0u
    let mutable code = 0u
    let mutable at = 0
    let mutable pos = 0
    let mutable dictStart = 0

    let next () =
        if at >= src.Length then
            failwith "LZMA: 途中で切れている"

        at <- at + 1
        src[at - 1]

    let normalize () =
        if range < 0x1000000u then
            range <- range <<< 8
            code <- (code <<< 8) ||| uint32 (next ())

    let bit (probs: uint16[]) (i: int) =
        normalize ()
        let p = uint32 probs[i]
        let bound = (range >>> 11) * p

        if code < bound then
            range <- bound
            probs[i] <- uint16 (p + ((2048u - p) >>> 5))
            0
        else
            range <- range - bound
            code <- code - bound
            probs[i] <- uint16 (p - (p >>> 5))
            1

    let tree (probs: uint16[]) (offset: int) (bits: int) =
        let mutable m = 1

        for _ in 1..bits do
            m <- (m <<< 1) ||| bit probs (offset + m)

        m - (1 <<< bits)

    let reverseTree (probs: uint16[]) (offset: int) (bits: int) =
        let mutable m = 1
        let mutable v = 0

        for i in 0 .. bits - 1 do
            let b = bit probs (offset + m)
            m <- (m <<< 1) ||| b
            v <- v ||| (b <<< i)

        v

    let direct (bits: int) =
        let mutable v = 0u

        for _ in 1..bits do
            normalize ()
            range <- range >>> 1
            let one = code >= range

            if one then
                code <- code - range

            v <- (v <<< 1) ||| (if one then 1u else 0u)

        v

    let length (which: int) (posState: int) =
        let choice, low, mid, high = lengths[which]

        if bit choice 0 = 0 then 2 + tree low (posState <<< 3) 3
        elif bit choice 1 = 0 then 10 + tree mid (posState <<< 3) 3
        else 18 + tree high 0 8

    let distance (len: int) =
        let slot = tree slots[min (len - 2) 3] 0 6

        if slot < 4 then
            uint32 slot
        else
            let bits = (slot >>> 1) - 1
            let start = uint32 (2 ||| (slot &&& 1)) <<< bits

            if slot < 14 then
                start + uint32 (reverseTree special (int start - slot) bits)
            else
                let high = direct (bits - 4) <<< 4
                start + high + uint32 (reverseTree align 0 4)

    let put (b: byte) =
        out[pos] <- b
        pos <- pos + 1

    let back () =
        let reach = uint32 (pos - dictStart)

        if reps[0] >= reach || reps[0] >= dictSize then
            failwith "LZMA: まだ無い所を指している"

        pos - int reps[0] - 1

    let copy (limit: int) (len: int) =
        let from = back ()

        if len > limit - pos then
            failwith "LZMA: 広げた大きさを超える"

        for i in 0 .. len - 1 do
            put out[from + i]

    let byteLiteral () =
        let here = pos - dictStart
        let prev = if here > 0 then int out[pos - 1] else 0
        let offset = 0x300 * (((here &&& lpMask) <<< lc) + (prev >>> (8 - lc)))
        let mutable sym = 1

        if state >= 7 then
            let mutable m = int out[back ()]
            let mutable same = true

            while same && sym < 0x100 do
                let want = (m >>> 7) &&& 1
                m <- m <<< 1
                let b = bit literal (offset + ((1 + want) <<< 8) + sym)
                sym <- (sym <<< 1) ||| b
                same <- b = want

        while sym < 0x100 do
            sym <- (sym <<< 1) ||| bit literal (offset + sym)

        put (byte sym)

        state <-
            if state < 4 then 0
            elif state < 10 then state - 3
            else state - 6

    let toFront (i: int) =
        let d = reps[i]
        Array.Copy(reps, 0, reps, 1, i)
        reps[0] <- d

    member _.At
        with get () = at
        and set v = at <- v

    member _.Pos = pos

    member _.ResetDict() = dictStart <- pos

    member _.SetProps(packed: int) =
        if packed >= 225 then
            failwith "LZMA: lc・lp・pb が範囲の外"

        lc <- packed % 9
        lpMask <- (1 <<< (packed / 9 % 5)) - 1
        pbMask <- (1 <<< (packed / 45)) - 1
        literal <- fresh (0x300 <<< (lc + packed / 9 % 5))

    member _.ResetState() =
        for a in
            [ isMatch
              isRep0Long
              isRep
              isRepG0
              isRepG1
              isRepG2
              special
              align
              literal ] do
            Array.Fill(a, 1024us)

        for a in slots do
            Array.Fill(a, 1024us)

        for a, b, c, d in lengths do
            for probs in [ a; b; c; d ] do
                Array.Fill(probs, 1024us)

        state <- 0
        Array.Clear reps

    member _.Raw(count: int) =
        if count > src.Length - at || count > out.Length - pos then
            failwith "LZMA: 途中で切れている"

        Array.Copy(src, at, out, pos, count)
        at <- at + count
        pos <- pos + count

    member _.Run(limit: int) =
        if limit > out.Length then
            failwith "LZMA: 広げた大きさを超える"

        if next () <> 0uy then
            failwith "LZMA: 頭が 0 でない"

        range <- UInt32.MaxValue
        code <- 0u

        for _ in 1..4 do
            code <- (code <<< 8) ||| uint32 (next ())

        while pos < limit do
            let posState = (pos - dictStart) &&& pbMask
            let here = (state <<< 4) + posState

            if bit isMatch here = 0 then
                byteLiteral ()
            elif bit isRep state = 0 then
                let len = length 0 posState
                Array.Copy(reps, 0, reps, 1, 3)
                reps[0] <- distance len
                state <- if state < 7 then 7 else 10
                copy limit len
            else
                let which =
                    if bit isRepG0 state = 0 then
                        (if bit isRep0Long here = 0 then -1 else 0)
                    elif bit isRepG1 state = 0 then
                        1
                    else
                        2 + bit isRepG2 state

                if which < 0 then
                    state <- if state < 7 then 9 else 11
                    copy limit 1
                else
                    toFront which
                    let len = length 1 posState
                    state <- if state < 7 then 8 else 11
                    copy limit len

        normalize ()
        code = 0u

let private buffer (size: int64) =
    if size < 0L || size > int64 Array.MaxLength then
        failwith "LZMA: 広げた大きさが範囲の外"

    Array.zeroCreate<byte> (int size)

let lzma1 (props: int) (dictSize: uint32) (size: int64) (packed: byte[]) : byte[] =
    let out = buffer size
    let d = Decoder(packed, out, max 4096u dictSize)
    d.SetProps props
    d.Run out.Length |> ignore
    out

let lzma2 (dictSize: uint32) (size: int64) (packed: byte[]) : byte[] =
    let out = buffer size
    let d = Decoder(packed, out, dictSize)
    let mutable needDict = true
    let mutable needProps = true
    let mutable needState = true

    let next () =
        if d.At >= packed.Length then
            failwith "LZMA2: 途中で切れている"

        d.At <- d.At + 1
        int packed[d.At - 1]

    let word () =
        let high = next ()
        (high <<< 8) + next ()

    let mutable control = next ()

    while control <> 0 do
        if control = 1 || control >= 0xE0 then
            d.ResetDict()
            needDict <- false
        elif needDict then
            failwith "LZMA2: 辞書を作らずに始まっている"

        if control >= 0x80 then
            let reset = (control >>> 5) &&& 3
            let size = ((control &&& 0x1F) <<< 16) + word () + 1
            let length = word () + 1

            if reset >= 2 then
                let props = next ()

                if props % 9 + props / 9 % 5 > 4 then
                    failwith "LZMA2: lc と lp の和が 4 を超える"

                d.SetProps props
                needProps <- false
            elif needProps then
                failwith "LZMA2: lc・lp・pb が無い"

            if reset >= 1 then
                d.ResetState()
                needState <- false
            elif needState then
                failwith "LZMA2: 状態を作らずに始まっている"

            let stop = d.At + length

            if not (d.Run(d.Pos + size)) || d.At <> stop then
                failwith "LZMA2: 塊の大きさが合わない"
        elif control <= 2 then
            d.Raw(word () + 1)

            if control = 1 then
                needProps <- true
                needState <- true
        else
            failwith $"LZMA2: 知らない塊 {control}"

        control <- next ()

    if d.Pos <> out.Length then
        failwith "LZMA2: 広げた大きさが合わない"

    out
