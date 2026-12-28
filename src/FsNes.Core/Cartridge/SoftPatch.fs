namespace FsNes.Core.Cartridge

module SoftPatch =

    type Kind =
        | Ips
        | Bps

    type PatchError =
        | BadMagic
        | Truncated
        | TooLarge of int
        | SourceMismatch
        | TargetMismatch
        | PatchCorrupt
        | OutOfRange
        | NotINes
        | EmptyPrg

    let describe (e: PatchError) : string =
        match e with
        | BadMagic -> "NOT A PATCH"
        | Truncated -> "PATCH TRUNCATED"
        | TooLarge n -> sprintf "PATCH TOO LARGE (%d BYTES)" n
        | SourceMismatch -> "ROM DOES NOT MATCH PATCH"
        | TargetMismatch -> "PATCHED CRC MISMATCH"
        | PatchCorrupt -> "PATCH CRC MISMATCH"
        | OutOfRange -> "PATCH READS OUTSIDE ROM"
        | NotINes -> "PATCHED ROM IS NOT INES"
        | EmptyPrg -> "PATCHED ROM HAS NO PRG"

    let kindOf (fileName: string) : Kind option =
        let n = fileName.ToLowerInvariant()

        if n.EndsWith ".ips" then Some Ips
        elif n.EndsWith ".bps" then Some Bps
        else None

    let limitFor (sourceLength: int) : int = max (sourceLength * 4) (1024 * 1024)

    let private crcBytes (data: byte[]) (start: int) (count: int) : byte[] =
        let c = HeaderOverride.crc32 (Array.sub data start count)

        [| byte (c &&& 0xFFu)
           byte ((c >>> 8) &&& 0xFFu)
           byte ((c >>> 16) &&& 0xFFu)
           byte ((c >>> 24) &&& 0xFFu) |]

    let private crcMatches (data: byte[]) (start: int) (count: int) (footer: byte[]) (at: int) : bool =
        let c = crcBytes data start count

        c.[0] = footer.[at]
        && c.[1] = footer.[at + 1]
        && c.[2] = footer.[at + 2]
        && c.[3] = footer.[at + 3]

    type private IpsRecord =
        { Offset: int
          Size: int
          Fill: byte option
          DataAt: int }

    let applyIps (source: byte[]) (patch: byte[]) : Result<byte[], PatchError> =
        let isMagic =
            patch.Length >= 5
            && patch.[0] = 0x50uy
            && patch.[1] = 0x41uy
            && patch.[2] = 0x54uy
            && patch.[3] = 0x43uy
            && patch.[4] = 0x48uy

        if not isMagic then
            Error BadMagic
        else
            let limit = limitFor source.Length
            let records = ResizeArray<IpsRecord>()
            let mutable pos = 5
            let mutable finished = false
            let mutable truncateTo = None
            let mutable error = None
            let mutable size = source.Length

            let isEof (p: int) =
                p + 3 <= patch.Length
                && patch.[p] = 0x45uy
                && patch.[p + 1] = 0x4Fuy
                && patch.[p + 2] = 0x46uy
                && (patch.Length - (p + 3) = 0 || patch.Length - (p + 3) = 3)

            while not finished && error.IsNone do
                if isEof pos then
                    finished <- true

                    if patch.Length - (pos + 3) = 3 then
                        truncateTo <-
                            Some(
                                (int patch.[pos + 3] <<< 16)
                                ||| (int patch.[pos + 4] <<< 8)
                                ||| int patch.[pos + 5]
                            )
                elif pos + 5 > patch.Length then
                    error <- Some Truncated
                else
                    let offset =
                        (int patch.[pos] <<< 16) ||| (int patch.[pos + 1] <<< 8) ||| int patch.[pos + 2]

                    let n = (int patch.[pos + 3] <<< 8) ||| int patch.[pos + 4]

                    if n = 0 then
                        if pos + 8 > patch.Length then
                            error <- Some Truncated
                        else
                            let run = (int patch.[pos + 5] <<< 8) ||| int patch.[pos + 6]

                            records.Add
                                { Offset = offset
                                  Size = run
                                  Fill = Some patch.[pos + 7]
                                  DataAt = 0 }

                            size <- max size (offset + run)
                            pos <- pos + 8
                    elif pos + 5 + n > patch.Length then
                        error <- Some Truncated
                    else
                        records.Add
                            { Offset = offset
                              Size = n
                              Fill = None
                              DataAt = pos + 5 }

                        size <- max size (offset + n)
                        pos <- pos + 5 + n

                    if error.IsNone && size > limit then
                        error <- Some(TooLarge size)

            match error, truncateTo with
            | Some e, _ -> Error e
            | None, Some t when t > limit -> Error(TooLarge t)
            | None, _ ->
                let out = Array.zeroCreate<byte> size
                Array.blit source 0 out 0 source.Length

                for r in records do
                    match r.Fill with
                    | Some v -> Array.fill out r.Offset r.Size v
                    | None -> Array.blit patch r.DataAt out r.Offset r.Size

                match truncateTo with
                | Some t when t < out.Length -> Ok(Array.sub out 0 t)
                | _ -> Ok out

    let applyBps (source: byte[]) (patch: byte[]) : Result<byte[], PatchError> =
        let isMagic =
            patch.Length >= 4
            && patch.[0] = 0x42uy
            && patch.[1] = 0x50uy
            && patch.[2] = 0x53uy
            && patch.[3] = 0x31uy

        if not isMagic then
            Error BadMagic
        elif patch.Length < 4 + 3 + 12 then
            Error Truncated
        elif not (crcMatches patch 0 (patch.Length - 4) patch (patch.Length - 4)) then
            Error PatchCorrupt
        else
            let limit = limitFor source.Length
            let actionsEnd = patch.Length - 12
            let mutable pos = 4

            let decode () : int64 option =
                let mutable data = 0L
                let mutable shift = 1L
                let mutable result = None
                let mutable stop = false

                while not stop do
                    if pos >= actionsEnd then
                        stop <- true
                    else
                        let x = int64 patch.[pos]
                        pos <- pos + 1
                        data <- data + (x &&& 0x7FL) * shift

                        if x &&& 0x80L <> 0L then
                            result <- Some data
                            stop <- true
                        else
                            shift <- shift <<< 7
                            data <- data + shift

                            if data > int64 System.Int32.MaxValue then
                                stop <- true

                result

            match decode (), decode (), decode () with
            | Some sourceSize, Some targetSize, Some metaSize ->
                if sourceSize <> int64 source.Length then
                    Error SourceMismatch
                elif not (crcMatches source 0 source.Length patch (patch.Length - 12)) then
                    Error SourceMismatch
                elif targetSize > int64 limit then
                    Error(TooLarge(int (min targetSize (int64 System.Int32.MaxValue))))
                elif int64 pos + metaSize > int64 actionsEnd then
                    Error Truncated
                else
                    pos <- pos + int metaSize
                    let target = Array.zeroCreate<byte> (int targetSize)
                    let mutable outAt = 0
                    let mutable sourceRel = 0L
                    let mutable targetRel = 0L
                    let mutable error = None

                    while error.IsNone && pos < actionsEnd do
                        match decode () with
                        | None -> error <- Some Truncated
                        | Some d ->
                            let command = int (d &&& 3L)
                            let length = (d >>> 2) + 1L

                            if int64 outAt + length > int64 target.Length then
                                error <- Some OutOfRange
                            else
                                let n = int length

                                match command with
                                | 0 ->
                                    if outAt + n > source.Length then
                                        error <- Some OutOfRange
                                    else
                                        Array.blit source outAt target outAt n
                                        outAt <- outAt + n
                                | 1 ->
                                    if pos + n > actionsEnd then
                                        error <- Some Truncated
                                    else
                                        Array.blit patch pos target outAt n
                                        pos <- pos + n
                                        outAt <- outAt + n
                                | _ ->
                                    match decode () with
                                    | None -> error <- Some Truncated
                                    | Some r ->
                                        let delta = (if r &&& 1L <> 0L then -1L else 1L) * (r >>> 1)

                                        if command = 2 then
                                            sourceRel <- sourceRel + delta

                                            if sourceRel < 0L || sourceRel + length > int64 source.Length then
                                                error <- Some OutOfRange
                                            else
                                                Array.blit source (int sourceRel) target outAt n
                                                sourceRel <- sourceRel + length
                                                outAt <- outAt + n
                                        else
                                            targetRel <- targetRel + delta

                                            if targetRel < 0L || targetRel >= int64 outAt then
                                                error <- Some OutOfRange
                                            else
                                                let from = int targetRel

                                                for i in 0 .. n - 1 do
                                                    target.[outAt + i] <- target.[from + i]

                                                targetRel <- targetRel + length
                                                outAt <- outAt + n

                    match error with
                    | Some e -> Error e
                    | None when outAt <> target.Length -> Error Truncated
                    | None when not (crcMatches target 0 target.Length patch (patch.Length - 8)) -> Error TargetMismatch
                    | None -> Ok target
            | _ -> Error Truncated

    let apply (kind: Kind) (source: byte[]) (patch: byte[]) : Result<byte[], PatchError> =
        match kind with
        | Ips -> applyIps source patch
        | Bps -> applyBps source patch

    let applyRom (kind: Kind) (rom: byte[]) (patch: byte[]) : Result<byte[], PatchError> =
        match apply kind rom patch with
        | Error e -> Error e
        | Ok patched ->
            match INes.parse patched with
            | Error(INes.FileTooSmall _)
            | Error INes.InvalidMagic -> Error NotINes
            | Error INes.EmptyPrgRom -> Error EmptyPrg
            | _ -> Ok patched

    let applyFile (fileName: string) (rom: byte[]) (patch: byte[]) : Result<byte[], string> =
        match kindOf fileName with
        | None -> Error(describe BadMagic)
        | Some kind -> applyRom kind rom patch |> Result.mapError describe
