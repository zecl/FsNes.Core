namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper88 =

    [<Literal>]
    let private Bank1 = 0x400

    let chrBankOffsets (state: Mapper206.State) : int[] =
        let b i = int state.Banks.[i]
        let r0 = (b 0 &&& 0x3F) &&& 0xFE
        let r1 = (b 1 &&& 0x3F) &&& 0xFE

        [| r0
           r0 + 1
           r1
           r1 + 1
           b 2 ||| 0x40
           b 3 ||| 0x40
           b 4 ||| 0x40
           b 5 ||| 0x40 |]
        |> Array.map (fun bank -> bank * Bank1)

    let chrBankOffsetsInto (buf: int[]) (state: Mapper206.State) : unit =
        let b i = int state.Banks.[i]
        let r0 = (b 0 &&& 0x3F) &&& 0xFE
        let r1 = (b 1 &&& 0x3F) &&& 0xFE

        buf.[0] <- r0 * Bank1
        buf.[1] <- (r0 + 1) * Bank1
        buf.[2] <- r1 * Bank1
        buf.[3] <- (r1 + 1) * Bank1
        buf.[4] <- (b 2 ||| 0x40) * Bank1
        buf.[5] <- (b 3 ||| 0x40) * Bank1
        buf.[6] <- (b 4 ||| 0x40) * Bank1
        buf.[7] <- (b 5 ||| 0x40) * Bank1
