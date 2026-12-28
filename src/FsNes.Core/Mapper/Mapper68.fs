namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper68 =

    [<Literal>]
    let private Bank16 = 0x4000

    [<Literal>]
    let private Chr2k = 0x800

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Chr: byte[]
          Nt: byte[]
          PrgBank: byte
          Mirror: byte
          UseChrNt: bool
          PrgRam: bool }

    let initial: State =
        { Chr = Array.zeroCreate 4
          Nt = Array.zeroCreate 2
          PrgBank = 0uy
          Mirror = 0uy
          UseChrNt = false
          PrgRam = false }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF000 with
        | 0x8000
        | 0x9000
        | 0xA000
        | 0xB000 ->
            let reg = (int addr >>> 12) - 8
            let chr = Array.copy state.Chr
            chr.[reg] <- value
            { state with Chr = chr }
        | 0xC000 ->
            let nt = Array.copy state.Nt
            nt.[0] <- value ||| 0x80uy
            { state with Nt = nt }
        | 0xD000 ->
            let nt = Array.copy state.Nt
            nt.[1] <- value ||| 0x80uy
            { state with Nt = nt }
        | 0xE000 ->
            { state with
                Mirror = value &&& 0x03uy
                UseChrNt = (value &&& 0x10uy) <> 0uy }
        | 0xF000 ->
            { state with
                PrgBank = value &&& 0x0Fuy
                PrgRam = (value &&& 0x10uy) <> 0uy }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)

        let bank16 =
            if addr < 0xC000us then
                int state.PrgBank % numBank16
            else
                numBank16 - 1

        cart.PrgRom.[(bank16 * Bank16 + (int addr &&& 0x3FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank16 = max 1 (cart.PrgRom.Length / Bank16)
        let sw = (int state.PrgBank % numBank16) * Bank16
        let fixedLast = (numBank16 - 1) * Bank16

        [| sw; sw + 0x2000; fixedLast; fixedLast + 0x2000 |]
        |> Array.map (fun o -> o % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        [| for r in 0..3 do
               let bank2k = int state.Chr.[r] % numChr2k
               yield bank2k * Chr2k
               yield bank2k * Chr2k + Chr1k |]


    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numChr2k = max 1 (cart.ChrRom.Length / Chr2k)

        for r in 0..3 do
            let bank2k = int state.Chr.[r] % numChr2k
            buf.[r * 2] <- bank2k * Chr2k
            buf.[r * 2 + 1] <- bank2k * Chr2k + Chr1k

    let ntSources (state: State) (cart: Cartridge) : int[] =
        let numChr1k = max 1 (cart.ChrRom.Length / Chr1k)

        Array.init 4 (fun i ->
            let reg =
                match state.Mirror with
                | 0uy -> i &&& 1
                | 1uy -> (i >>> 1) &&& 1
                | 2uy -> 0
                | _ -> 1

            if state.UseChrNt then
                (int state.Nt.[reg] % numChr1k) * Chr1k
            else
                -(reg + 1))

    let prgRamEnabled (state: State) : bool = state.PrgRam
