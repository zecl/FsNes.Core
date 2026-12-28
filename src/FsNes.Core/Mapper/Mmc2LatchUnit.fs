namespace FsNes.Core.Mapper

type Mmc2LatchUnit() =

    let mutable state = Mmc2Latch.initial

    member _.ApplyChrWrite(addr: uint16, value: byte) =
        state <- Mmc2Latch.write state addr value

    member _.ApplyFetch(addr: uint16) : bool =
        if addr &&& 0x0FC8us <> 0x0FC8us then
            false
        else
            let next = Mmc2Latch.applyFetch state addr

            if next.Latch0 <> state.Latch0 || next.Latch1 <> state.Latch1 then
                state <- next
                true
            else
                false

    member internal _.Selection(table: int) : int =
        let struct (latch, fd, fe) =
            if table = 0 then
                struct (state.Latch0, state.Bank0FD, state.Bank0FE)
            else
                struct (state.Latch1, state.Bank1FD, state.Bank1FE)

        let selected =
            match latch with
            | Mmc2Latch.FD -> 0
            | Mmc2Latch.FE -> 1

        selected ||| (fd <<< 1) ||| (fe <<< 6)

    member _.ChrBankOffsets(chrLen: int) : int[] = Mmc2Latch.chrBankOffsets state chrLen

    member _.ChrBankOffsetsInto(buf: int[], chrLen: int) : unit =
        Mmc2Latch.chrBankOffsetsInto buf state chrLen

    member _.FullSnapshot() : Mmc2Latch.State = state

    member _.Restore(s: Mmc2Latch.State) = state <- s
