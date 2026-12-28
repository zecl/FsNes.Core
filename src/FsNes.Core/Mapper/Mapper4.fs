namespace FsNes.Core.Mapper

open FsNes.Core
open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper4 =

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    type State =
        { BankSelect: byte
          Banks: byte[]
          Mirror: NametableMirror
          PrgRamProtect: byte }

    let initial: State =
        { BankSelect = 0uy
          Banks = Array.zeroCreate 8
          Mirror = Vertical
          PrgRamProtect = 0uy }

    let write (state: State) (addr: uint16) (value: byte) : State =
        let a = int addr

        if a < 0xA000 then
            if a &&& 1 = 0 then
                { state with BankSelect = value }
            else
                let banks = Array.copy state.Banks
                banks.[int (state.BankSelect &&& 0x07uy)] <- value
                { state with Banks = banks }
        elif a < 0xC000 then
            if a &&& 1 = 0 then
                { state with
                    Mirror = (if value &&& 1uy = 0uy then Vertical else Horizontal) }
            else
                { state with PrgRamProtect = value }
        else
            state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let prgMode = (int state.BankSelect >>> 6) &&& 1
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)
        let r6 = int (FastArray.itemUnchecked 6 state.Banks) % numBank8
        let r7 = int (FastArray.itemUnchecked 7 state.Banks) % numBank8
        let region = (int addr - 0x8000) / Bank8

        let bank8 =
            match prgMode, region with
            | 0, 0 -> r6
            | 0, 2 -> secondLast
            | 1, 0 -> secondLast
            | 1, 2 -> r6
            | _, 1 -> r7
            | _, _ -> last

        FastArray.itemUnchecked ((bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length) cart.PrgRom

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let prgMode = (int state.BankSelect >>> 6) &&& 1
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)
        let r6 = int state.Banks.[6] % numBank8
        let r7 = int state.Banks.[7] % numBank8

        Array.init 4 (fun region ->
            let bank8 =
                match prgMode, region with
                | 0, 0 -> r6
                | 0, 2 -> secondLast
                | 1, 0 -> secondLast
                | 1, 2 -> r6
                | _, 1 -> r7
                | _, _ -> last

            (bank8 * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) : int[] =
        let b i = int state.Banks.[i]
        let r0 = b 0 &&& 0xFE
        let r1 = b 1 &&& 0xFE

        let slots1k =
            if (int state.BankSelect >>> 7) &&& 1 = 0 then
                [| r0; r0 + 1; r1; r1 + 1; b 2; b 3; b 4; b 5 |]
            else
                [| b 2; b 3; b 4; b 5; r0; r0 + 1; r1; r1 + 1 |]

        slots1k |> Array.map (fun bank -> bank * Bank1)

    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        let b i =
            int (FsNes.Core.FastArray.itemUnchecked i state.Banks)

        let r0 = b 0 &&& 0xFE
        let r1 = b 1 &&& 0xFE

        if (int state.BankSelect >>> 7) &&& 1 = 0 then
            FsNes.Core.FastArray.setUnchecked 0 (r0 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 1 ((r0 + 1) * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 2 (r1 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 3 ((r1 + 1) * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 4 (b 2 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 5 (b 3 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 6 (b 4 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 7 (b 5 * Bank1) buf
        else
            FsNes.Core.FastArray.setUnchecked 0 (b 2 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 1 (b 3 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 2 (b 4 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 3 (b 5 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 4 (r0 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 5 ((r0 + 1) * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 6 (r1 * Bank1) buf
            FsNes.Core.FastArray.setUnchecked 7 ((r1 + 1) * Bank1) buf

    let mirror (state: State) : NametableMirror = state.Mirror

    let irqOnlyOnReachingZero (submapper: int option) : bool =
        match submapper with
        | Some 1
        | Some 4 -> true
        | _ -> false
