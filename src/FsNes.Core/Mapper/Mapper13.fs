namespace FsNes.Core.Mapper

module Mapper13 =


    [<Literal>]
    let private Bank1 = 0x400

    [<Literal>]
    let private Bank4 = 0x1000

    type State = { ChrBank: int }

    let initial: State = { ChrBank = 0 }

    let write (_state: State) (value: byte) : State = { ChrBank = int value &&& 3 }

    let chrBankOffsets (state: State) : int[] =
        let baseHi = state.ChrBank * Bank4

        [| 0
           Bank1
           Bank1 * 2
           Bank1 * 3
           baseHi
           baseHi + Bank1
           baseHi + Bank1 * 2
           baseHi + Bank1 * 3 |]


    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        let baseHi = state.ChrBank * Bank4

        for i in 0..3 do
            buf.[i] <- i * Bank1
            buf.[i + 4] <- baseHi + i * Bank1
