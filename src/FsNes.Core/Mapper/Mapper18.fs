namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper18 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    type State =
        { Prg: int[]
          Chr: int[]
          Mirror: NametableMirror }

    let initial: State =
        { Prg = Array.zeroCreate 3
          Chr = Array.zeroCreate 8
          Mirror = Horizontal }

    let private mirrorOf (value: byte) : NametableMirror =
        match int value &&& 0x3 with
        | 0 -> Horizontal
        | 1 -> Vertical
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper

    let private setNibble (cur: int) (low: bool) (value: byte) : int =
        if low then
            (cur &&& 0xF0) ||| (int value &&& 0x0F)
        else
            (cur &&& 0x0F) ||| ((int value &&& 0x0F) <<< 4)

    let private updateBank (arr: int[]) (slot: int) (low: bool) (value: byte) : int[] =
        let next = Array.copy arr
        next.[slot] <- setNibble arr.[slot] low value
        next

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF003 with
        | 0x8000 ->
            { state with
                Prg = updateBank state.Prg 0 true value }
        | 0x8001 ->
            { state with
                Prg = updateBank state.Prg 0 false value }
        | 0x8002 ->
            { state with
                Prg = updateBank state.Prg 1 true value }
        | 0x8003 ->
            { state with
                Prg = updateBank state.Prg 1 false value }
        | 0x9000 ->
            { state with
                Prg = updateBank state.Prg 2 true value }
        | 0x9001 ->
            { state with
                Prg = updateBank state.Prg 2 false value }
        | 0xA000 ->
            { state with
                Chr = updateBank state.Chr 0 true value }
        | 0xA001 ->
            { state with
                Chr = updateBank state.Chr 0 false value }
        | 0xA002 ->
            { state with
                Chr = updateBank state.Chr 1 true value }
        | 0xA003 ->
            { state with
                Chr = updateBank state.Chr 1 false value }
        | 0xB000 ->
            { state with
                Chr = updateBank state.Chr 2 true value }
        | 0xB001 ->
            { state with
                Chr = updateBank state.Chr 2 false value }
        | 0xB002 ->
            { state with
                Chr = updateBank state.Chr 3 true value }
        | 0xB003 ->
            { state with
                Chr = updateBank state.Chr 3 false value }
        | 0xC000 ->
            { state with
                Chr = updateBank state.Chr 4 true value }
        | 0xC001 ->
            { state with
                Chr = updateBank state.Chr 4 false value }
        | 0xC002 ->
            { state with
                Chr = updateBank state.Chr 5 true value }
        | 0xC003 ->
            { state with
                Chr = updateBank state.Chr 5 false value }
        | 0xD000 ->
            { state with
                Chr = updateBank state.Chr 6 true value }
        | 0xD001 ->
            { state with
                Chr = updateBank state.Chr 6 false value }
        | 0xD002 ->
            { state with
                Chr = updateBank state.Chr 7 true value }
        | 0xD003 ->
            { state with
                Chr = updateBank state.Chr 7 false value }
        | 0xF002 -> { state with Mirror = mirrorOf value }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let a = int addr

        let bank =
            if a < 0xA000 then state.Prg.[0] % numBank8
            elif a < 0xC000 then state.Prg.[1] % numBank8
            elif a < 0xE000 then state.Prg.[2] % numBank8
            else numBank8 - 1

        let offset = bank * Bank8 + (a &&& 0x1FFF)
        cart.PrgRom.[offset % cart.PrgRom.Length]

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let chrLen = max 1 cart.ChrRom.Length
        state.Chr |> Array.map (fun b -> (b * Bank1) % chrLen)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let chrLen = max 1 cart.ChrRom.Length

        for i in 0..7 do
            buf.[i] <- (state.Chr.[i] * Bank1) % chrLen

    let mirror (state: State) : NametableMirror = state.Mirror

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1

        [| (state.Prg.[0] % numBank8) * Bank8
           (state.Prg.[1] % numBank8) * Bank8
           (state.Prg.[2] % numBank8) * Bank8
           last * Bank8 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)
