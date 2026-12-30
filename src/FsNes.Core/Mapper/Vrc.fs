namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Vrc =

    type Wram =
        | OneBitLatch
        | AlwaysOn
        | Switched of onAtStart: bool

    type Variant =
        { Mapper: int
          A0Bits: int[]
          A1Bits: int[]
          IsVrc2: bool
          Wram: Wram
          Chr9bitShift: bool }

    let private board (mapper: int) (a0: int[]) (a1: int[]) (isVrc2: bool) (wram: Wram) : Variant =
        { Mapper = mapper
          A0Bits = a0
          A1Bits = a1
          IsVrc2 = isVrc2
          Wram = wram
          Chr9bitShift = (mapper = 22) }

    let variantForBoard (mapper: int) (submapper: int option) : Variant =
        match mapper, submapper with
        | 22, _ -> board 22 [| 1 |] [| 0 |] true OneBitLatch
        | 21, Some 1 -> board 21 [| 1 |] [| 2 |] false (Switched false)
        | 21, Some 2 -> board 21 [| 6 |] [| 7 |] false (Switched false)
        | 21, _ -> board 21 [| 1; 6 |] [| 2; 7 |] false (Switched false)
        | 23, Some 1 -> board 23 [| 0 |] [| 1 |] false (Switched false)
        | 23, Some 2 -> board 23 [| 2 |] [| 3 |] false (Switched false)
        | 23, Some 3 -> board 23 [| 0 |] [| 1 |] true OneBitLatch
        | 23, _ -> board 23 [| 0; 2 |] [| 1; 3 |] false (Switched true)
        | _, Some 1 -> board 25 [| 1 |] [| 0 |] false (Switched false)
        | _, Some 2 -> board 25 [| 3 |] [| 2 |] false (Switched false)
        | _, Some 3 -> board 25 [| 1 |] [| 0 |] true AlwaysOn
        | _ -> board 25 [| 1; 3 |] [| 0; 2 |] false (Switched true)

    let variantFor (mapper: int) : Variant = variantForBoard mapper None

    let regIndex (v: Variant) (addr: uint16) : int =
        let a = int addr

        let orBits (bits: int[]) =
            let mutable acc = 0

            for b in bits do
                acc <- acc ||| ((a >>> b) &&& 1)

            acc

        (orBits v.A0Bits) ||| ((orBits v.A1Bits) <<< 1)

    let regGroup (addr: uint16) : int = int addr &&& 0xF000

    [<Literal>]
    let private Bank8 = 0x2000

    type State =
        { PrgLow: int
          PrgHigh: int
          Chr: int[]
          Mirror: NametableMirror
          PrgSwap: bool
          WramBit: bool }

    let initial: State =
        { PrgLow = 0
          PrgHigh = 0
          Chr = Array.zeroCreate 8
          Mirror = Vertical
          PrgSwap = false
          WramBit = false }

    let initialFor (v: Variant) : State =
        { initial with
            WramBit = (v.Wram = Switched true) }

    let vrc2Mirror (mirror: NametableMirror) : NametableMirror =
        match mirror with
        | SingleScreenLower -> Vertical
        | SingleScreenUpper -> Horizontal
        | other -> other

    let withVrc2Limits (state: State) : State =
        { state with
            Chr = state.Chr |> Array.map (fun bank -> bank &&& 0xFF)
            Mirror = vrc2Mirror state.Mirror
            PrgSwap = false }

    let private mirrorOf (isVrc2: bool) (value: byte) : NametableMirror =
        if isVrc2 then
            if value &&& 1uy = 0uy then Vertical else Horizontal
        else
            match int value &&& 0x3 with
            | 0 -> Vertical
            | 1 -> Horizontal
            | 2 -> SingleScreenLower
            | _ -> SingleScreenUpper

    let write (v: Variant) (state: State) (addr: uint16) (value: byte) : State =
        match regGroup addr with
        | 0x8000 ->
            { state with
                PrgLow = int value &&& 0x3F }
        | 0xA000 ->
            { state with
                PrgHigh = int value &&& 0x3F }
        | 0x9000 ->
            let sub = regIndex v addr

            if (not v.IsVrc2) && (sub = 2 || sub = 3) then
                { state with
                    PrgSwap = value &&& 0x02uy <> 0uy
                    WramBit = value &&& 0x01uy <> 0uy }
            else
                { state with
                    Mirror = mirrorOf v.IsVrc2 value }
        | group when group >= 0xB000 && group <= 0xE000 ->
            let sub = regIndex v addr
            let bank = ((group - 0xB000) / 0x1000) * 2 + (sub >>> 1)
            let isHigh = sub &&& 1 = 1
            let chr = Array.copy state.Chr

            chr.[bank] <-
                if isHigh then
                    (chr.[bank] &&& 0x0F)
                    ||| ((int value &&& (if v.IsVrc2 then 0x0F else 0x1F)) <<< 4)
                else
                    (chr.[bank] &&& ~~~0x0F) ||| (int value &&& 0x0F)

            { state with Chr = chr }
        | _ -> state

    let holds (v: Variant) (state: State) (addr: uint16) (value: byte) : bool =
        match regGroup addr with
        | 0x8000 -> state.PrgLow = (int value &&& 0x3F)
        | 0xA000 -> state.PrgHigh = (int value &&& 0x3F)
        | 0x9000 ->
            if (not v.IsVrc2) && regIndex v addr >= 2 then
                state.PrgSwap = (value &&& 0x02uy <> 0uy)
                && state.WramBit = (value &&& 0x01uy <> 0uy)
            else
                state.Mirror = mirrorOf v.IsVrc2 value
        | group when group >= 0xB000 && group <= 0xE000 ->
            let sub = regIndex v addr
            let bank = state.Chr.[((group - 0xB000) >>> 12) * 2 + (sub >>> 1)]

            if sub &&& 1 = 1 then
                (bank >>> 4) = (int value &&& (if v.IsVrc2 then 0x0F else 0x1F))
            else
                (bank &&& 0x0F) = (int value &&& 0x0F)
        | _ -> false

    let movesPrg (v: Variant) (state: State) (addr: uint16) (value: byte) : bool =
        match regGroup addr with
        | 0x8000
        | 0xA000 -> true
        | 0x9000 ->
            (not v.IsVrc2)
            && regIndex v addr >= 2
            && state.WramBit = (value &&& 0x01uy <> 0uy)
        | _ -> false

    let cpuRead (v: Variant) (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)
        let region = (int addr - 0x8000) / Bank8

        let bank8 =
            match region with
            | 0 ->
                if state.PrgSwap then
                    secondLast
                else
                    state.PrgLow % numBank8
            | 1 -> state.PrgHigh % numBank8
            | 2 ->
                if state.PrgSwap then
                    state.PrgLow % numBank8
                else
                    secondLast
            | _ -> last

        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let chrBankOffsets (v: Variant) (state: State) : int[] =
        Array.init 8 (fun i ->
            let bank =
                if v.Chr9bitShift then
                    state.Chr.[i] >>> 1
                else
                    state.Chr.[i]

            bank * 0x400)

    let chrBankOffsetsInto (buf: int[]) (v: Variant) (state: State) : unit =
        for i in 0..7 do
            let bank =
                if v.Chr9bitShift then
                    state.Chr.[i] >>> 1
                else
                    state.Chr.[i]

            buf.[i] <- bank * 0x400

    let mirror (state: State) : NametableMirror = state.Mirror

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let secondLast = max 0 (last - 1)

        Array.init 4 (fun region ->
            let bank8 =
                match region with
                | 0 ->
                    if state.PrgSwap then
                        secondLast
                    else
                        state.PrgLow % numBank8
                | 1 -> state.PrgHigh % numBank8
                | 2 ->
                    if state.PrgSwap then
                        state.PrgLow % numBank8
                    else
                        secondLast
                | _ -> last

            (bank8 * Bank8) % cart.PrgRom.Length)

    let prgRamEnabled (v: Variant) (state: State) : bool =
        match v.Wram with
        | OneBitLatch -> false
        | AlwaysOn -> true
        | Switched _ -> state.WramBit

    let private latchAt (v: Variant) (addr: uint16) : bool =
        v.Wram = OneBitLatch && regGroup addr = 0x6000

    let latchRead (v: Variant) (state: State) (addr: uint16) (openBus: byte) : byte =
        if latchAt v addr then
            (openBus &&& 0xFEuy) ||| (if state.WramBit then 1uy else 0uy)
        else
            openBus

    let latchWrite (v: Variant) (state: State) (addr: uint16) (value: byte) : State =
        if latchAt v addr then
            { state with
                WramBit = value &&& 1uy <> 0uy }
        else
            state
