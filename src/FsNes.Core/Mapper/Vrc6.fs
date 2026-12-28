namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Vrc6 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr1k = 0x400

    let variantFor6 (mapper: int) : Vrc.Variant =
        if mapper = 26 then
            { Mapper = 26
              A0Bits = [| 1 |]
              A1Bits = [| 0 |]
              IsVrc2 = false
              Wram = Vrc.Switched false
              Chr9bitShift = false }
        else
            { Mapper = 24
              A0Bits = [| 0 |]
              A1Bits = [| 1 |]
              IsVrc2 = false
              Wram = Vrc.Switched false
              Chr9bitShift = false }

    type State =
        { Prg16: int
          Prg8: int
          Chr: int[]
          Banking: byte }

    let initial: State =
        { Prg16 = 0
          Prg8 = 0
          Chr = Array.zeroCreate 8
          Banking = 0x20uy }

    let mirror (state: State) : NametableMirror =
        match (int state.Banking >>> 2) &&& 0x3 with
        | 0 -> Vertical
        | 1 -> Horizontal
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper

    let write (v: Vrc.Variant) (state: State) (addr: uint16) (value: byte) : State =
        match Vrc.regGroup addr with
        | 0x8000 ->
            { state with
                Prg16 = int value &&& 0x0F }
        | 0xC000 -> { state with Prg8 = int value &&& 0x1F }
        | 0xB000 when Vrc.regIndex v addr = 3 ->
            { state with
                Banking = value &&& 0xBFuy }
        | 0xD000
        | 0xE000 ->
            let baseIdx = if Vrc.regGroup addr = 0xE000 then 4 else 0
            let idx = baseIdx + Vrc.regIndex v addr
            let chr = Array.copy state.Chr
            chr.[idx] <- int value
            { state with Chr = chr }
        | _ -> state

    let cpuRead (v: Vrc.Variant) (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let a = int addr

        let offset =
            if a < 0xC000 then
                (state.Prg16 % numBank16) * Bank16 + (a - 0x8000)
            elif a < 0xE000 then
                (state.Prg8 % numBank8) * Bank8 + (a - 0xC000)
            else
                (numBank8 - 1) * Bank8 + (a - 0xE000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let private lowBitReplaced (state: State) : bool = state.Banking &&& 0x20uy <> 0uy

    let private withLowBit (bank: int) (bit: int) : int = (bank &&& ~~~1) ||| bit

    let private chrBank (state: State) (window: int) : int =
        let paired (register: int) =
            if lowBitReplaced state then
                withLowBit state.Chr.[register] (window &&& 1)
            else
                state.Chr.[register]

        match int state.Banking &&& 3 with
        | 0 -> state.Chr.[window]
        | 1 -> paired (window >>> 1)
        | _ when window < 4 -> state.Chr.[window]
        | _ -> paired (2 + (window >>> 1))

    let chrBankOffsets (state: State) : int[] =
        Array.init 8 (fun i -> chrBank state i * Chr1k)

    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        for i in 0..7 do
            buf.[i] <- chrBank state i * Chr1k

    let private ntBank (state: State) (window: int) : int =
        let register =
            match int state.Banking &&& 7 with
            | 0
            | 6
            | 7 -> 6 ||| (window >>> 1)
            | 1
            | 5 -> 4 ||| window
            | _ -> 6 ||| (window &&& 1)

        let bank = state.Chr.[register]

        if lowBitReplaced state then
            match int state.Banking &&& 0x0F with
            | 0
            | 7 -> withLowBit bank (window &&& 1)
            | 3
            | 4 -> withLowBit bank (window >>> 1)
            | 8
            | 15 -> withLowBit bank 0
            | 11
            | 12 -> withLowBit bank 1
            | _ -> bank
        else
            bank

    let usesNtSources (state: State) : bool = state.Banking &&& 0x33uy <> 0x20uy

    let ntSources (state: State) (cart: Cartridge) : int[] =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        Array.init 4 (fun i ->
            let bank = ntBank state i

            if state.Banking &&& 0x10uy <> 0uy then
                (bank % numChr1k) * Chr1k
            else
                -((bank &&& 1) + 1))

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)

        [| (state.Prg16 % numBank16) * Bank16
           (state.Prg16 % numBank16) * Bank16 + Bank8
           (state.Prg8 % numBank8) * Bank8
           (numBank8 - 1) * Bank8 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)

    let prgRamEnabled (state: State) : bool = state.Banking &&& 0x80uy <> 0uy
