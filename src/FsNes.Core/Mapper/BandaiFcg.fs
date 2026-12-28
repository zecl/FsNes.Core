namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module BandaiFcg =


    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Bank1 = 0x400

    type Variant =
        | Lz93d50
        | Fcg12
        | Lz93d50Sram
        | Lz93d50C01

    type State =
        { Prg16: int
          Chr: int[]
          Mirror: NametableMirror
          Variant: Variant
          PrgRam: bool }

    let initial: State =
        { Prg16 = 0
          Chr = Array.zeroCreate 8
          Mirror = Vertical
          Variant = Lz93d50
          PrgRam = false }

    let initialFcg12: State = { initial with Variant = Fcg12 }

    let initial153: State =
        { initial with
            Variant = Lz93d50Sram
            PrgRam = true }

    let initial159: State = { initial with Variant = Lz93d50C01 }

    let hasEeprom (variant: Variant) : bool =
        match variant with
        | Lz93d50
        | Lz93d50C01 -> true
        | Fcg12
        | Lz93d50Sram -> false

    let private mirrorOf (value: byte) : NametableMirror =
        match int value &&& 0x3 with
        | 0 -> Vertical
        | 1 -> Horizontal
        | 2 -> SingleScreenLower
        | _ -> SingleScreenUpper

    let write (state: State) (addr: uint16) (value: byte) : State =
        let inBand =
            match state.Variant with
            | Lz93d50
            | Lz93d50Sram
            | Lz93d50C01 -> addr >= 0x8000us
            | Fcg12 -> addr >= 0x6000us && addr < 0x8000us

        if not inBand then
            state
        else

            match int addr &&& 0x000F with
            | reg when reg <= 0x07 ->
                let chr = Array.copy state.Chr
                chr.[reg] <- int value
                { state with Chr = chr }
            | 0x08 ->
                { state with
                    Prg16 = int value &&& 0x0F }
            | 0x09 -> { state with Mirror = mirrorOf value }
            | 0x0D when state.Variant = Lz93d50Sram ->
                { state with
                    PrgRam = (int value &&& 0x20) <> 0 }
            | _ -> state

    let private outerBank (state: State) : int =
        if state.Variant = Lz93d50Sram then
            ((state.Chr.[0] ||| state.Chr.[1] ||| state.Chr.[2] ||| state.Chr.[3]) &&& 0x01)
            <<< 4
        else
            0

    let private prgBanks (state: State) (numBank16: int) : int * int =
        let outer = outerBank state

        let fixedBank =
            if state.Variant = Lz93d50Sram then
                (0x0F ||| outer) % numBank16
            else
                numBank16 - 1

        ((state.Prg16 ||| outer) % numBank16), fixedBank

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let variable, fixedBank = prgBanks state numBank16
        let a = int addr

        let offset =
            if a < 0xC000 then
                variable * Bank16 + (a - 0x8000)
            else
                fixedBank * Bank16 + (a - 0xC000)

        cart.PrgRom.[offset % cart.PrgRom.Length]

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        if state.Variant = Lz93d50Sram then
            Array.init 8 (fun i -> i * Bank1)
        else
            let chrLen = max 1 cart.ChrRom.Length
            state.Chr |> Array.map (fun b -> (b * Bank1) % chrLen)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        if state.Variant = Lz93d50Sram then
            for i in 0..7 do
                buf.[i] <- i * Bank1
        else
            let chrLen = max 1 cart.ChrRom.Length

            for i in 0..7 do
                buf.[i] <- (state.Chr.[i] * Bank1) % chrLen

    let mirror (state: State) : NametableMirror = state.Mirror

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let variable, fixedBank = prgBanks state numBank16

        [| variable * Bank16
           variable * Bank16 + 0x2000
           fixedBank * Bank16
           fixedBank * Bank16 + 0x2000 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)

    let prgRamEnabled (state: State) : bool = state.PrgRam
