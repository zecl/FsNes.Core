namespace FsNes.Core.Ppu

module PalFile =

    [<Literal>]
    let Bytes64 = 192

    [<Literal>]
    let Bytes512 = 1536

    let parse (bytes: byte[]) : Result<uint32[], string> =
        if bytes.Length = Bytes64 || bytes.Length = Bytes512 then
            Ok(
                Array.init 64 (fun i ->
                    0xFF000000u
                    ||| (uint32 bytes.[i * 3] <<< 16)
                    ||| (uint32 bytes.[i * 3 + 1] <<< 8)
                    ||| uint32 bytes.[i * 3 + 2])
            )
        else
            Error(sprintf "%d BYTES (192 OR 1536)" bytes.Length)

    let toBytes (palette: uint32[]) : byte[] =
        palette
        |> Array.collect (fun c ->
            [| byte ((c >>> 16) &&& 0xFFu)
               byte ((c >>> 8) &&& 0xFFu)
               byte (c &&& 0xFFu) |])
