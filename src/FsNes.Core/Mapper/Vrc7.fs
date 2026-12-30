namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Vrc7 =


    [<Literal>]
    let private Bank8 = 0x2000

    let variantFor7 (_mapper: int) : Vrc.Variant =
        { Mapper = 85
          A0Bits = [| 3; 4 |]
          A1Bits = [||]
          IsVrc2 = false
          Wram = Vrc.Switched false
          Chr9bitShift = false }

    type State =
        { Prg0: int
          Prg1: int
          Prg2: int
          Chr: int[]
          Mirror: NametableMirror
          PrgRamEnable: bool }

    let initial: State =
        { Prg0 = 0
          Prg1 = 0
          Prg2 = 0
          Chr = Array.zeroCreate 8
          Mirror = Vertical
          PrgRamEnable = false }

    let private mirrorOf (value: byte) : NametableMirror =
        match int value &&& 0x3 with
        | 0 -> Vertical
        | 1 -> Horizontal
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper

    let write (v: Vrc.Variant) (state: State) (addr: uint16) (value: byte) : State =
        match Vrc.regGroup addr with
        | 0x8000 ->
            if Vrc.regIndex v addr = 0 then
                { state with Prg0 = int value &&& 0x3F }
            else
                { state with Prg1 = int value &&& 0x3F }
        | 0x9000 when Vrc.regIndex v addr = 0 -> { state with Prg2 = int value &&& 0x3F }
        | group when group >= 0xA000 && group <= 0xD000 ->
            let bank = ((group - 0xA000) / 0x1000) * 2 + Vrc.regIndex v addr
            let chr = Array.copy state.Chr
            chr.[bank] <- int value
            { state with Chr = chr }
        | 0xE000 when Vrc.regIndex v addr = 0 ->
            { state with
                Mirror = mirrorOf value
                PrgRamEnable = value &&& 0x80uy <> 0uy }
        | _ -> state

    let holds (v: Vrc.Variant) (state: State) (addr: uint16) (value: byte) : bool =
        let sub = Vrc.regIndex v addr

        match Vrc.regGroup addr with
        | 0x8000 -> (if sub = 0 then state.Prg0 else state.Prg1) = (int value &&& 0x3F)
        | 0x9000 when sub = 0 -> state.Prg2 = (int value &&& 0x3F)
        | group when group >= 0xA000 && group <= 0xD000 -> state.Chr.[((group - 0xA000) >>> 12) * 2 + sub] = int value
        | _ -> false

    let movesPrg (v: Vrc.Variant) (addr: uint16) : bool =
        match Vrc.regGroup addr with
        | 0x8000 -> true
        | 0x9000 -> Vrc.regIndex v addr = 0
        | _ -> false

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let a = int addr

        let bank8 =
            match (a - 0x8000) / Bank8 with
            | 0 -> state.Prg0 % numBank8
            | 1 -> state.Prg1 % numBank8
            | 2 -> state.Prg2 % numBank8
            | _ -> numBank8 - 1

        cart.PrgRom.[(bank8 * Bank8 + (a &&& 0x1FFF)) % cart.PrgRom.Length]

    let chrBankOffsets (state: State) : int[] =
        Array.init 8 (fun i -> state.Chr.[i] * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        for i in 0..7 do
            buf.[i] <- state.Chr.[i] * 0x400

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)

        [| (state.Prg0 % numBank8) * Bank8
           (state.Prg1 % numBank8) * Bank8
           (state.Prg2 % numBank8) * Bank8
           (numBank8 - 1) * Bank8 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)

    let mirror (state: State) : NametableMirror = state.Mirror

    let prgRamEnabled (state: State) : bool = state.PrgRamEnable
