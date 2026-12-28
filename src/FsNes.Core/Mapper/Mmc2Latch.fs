namespace FsNes.Core.Mapper

module Mmc2Latch =

    type Latch =
        | FD
        | FE

    type State =
        { Latch0: Latch
          Latch1: Latch
          Bank0FD: int
          Bank0FE: int
          Bank1FD: int
          Bank1FE: int }

    let initial: State =
        { Latch0 = FD
          Latch1 = FD
          Bank0FD = 0
          Bank0FE = 0
          Bank1FD = 0
          Bank1FE = 0 }

    let latchEvent (addr: uint16) : (int * Latch) option =
        let a = int addr &&& 0x1FFF

        if a >= 0x0FD8 && a <= 0x0FDF then Some(0, FD)
        elif a >= 0x0FE8 && a <= 0x0FEF then Some(0, FE)
        elif a >= 0x1FD8 && a <= 0x1FDF then Some(1, FD)
        elif a >= 0x1FE8 && a <= 0x1FEF then Some(1, FE)
        else None

    let applyFetch (state: State) (addr: uint16) : State =
        match latchEvent addr with
        | Some(0, l) -> { state with Latch0 = l }
        | Some(_, l) -> { state with Latch1 = l }
        | None -> state

    let write (state: State) (addr: uint16) (value: byte) : State =
        let v = int value &&& 0x1F

        match int addr &&& 0xF000 with
        | 0xB000 -> { state with Bank0FD = v }
        | 0xC000 -> { state with Bank0FE = v }
        | 0xD000 -> { state with Bank1FD = v }
        | 0xE000 -> { state with Bank1FE = v }
        | _ -> state

    let currentBanks (state: State) : struct (int * int) =
        let b0 =
            match state.Latch0 with
            | FD -> state.Bank0FD
            | FE -> state.Bank0FE

        let b1 =
            match state.Latch1 with
            | FD -> state.Bank1FD
            | FE -> state.Bank1FE

        struct (b0, b1)

    let chrBankOffsets (state: State) (chrLen: int) : int[] =
        let num4k = max 1 (chrLen / 0x1000)
        let struct (b0, b1) = currentBanks state
        let n0 = ((b0 % num4k) + num4k) % num4k
        let n1 = ((b1 % num4k) + num4k) % num4k

        Array.init 8 (fun i ->
            if i < 4 then
                n0 * 0x1000 + i * 0x400
            else
                n1 * 0x1000 + (i - 4) * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) (chrLen: int) : unit =
        let num4k = max 1 (chrLen / 0x1000)
        let struct (b0, b1) = currentBanks state
        let n0 = ((b0 % num4k) + num4k) % num4k
        let n1 = ((b1 % num4k) + num4k) % num4k

        for i in 0..3 do
            buf.[i] <- n0 * 0x1000 + i * 0x400
            buf.[i + 4] <- n1 * 0x1000 + i * 0x400
