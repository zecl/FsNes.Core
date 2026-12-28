namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper82 =

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr1k = 0x400

    type State =
        { Chr: byte[]
          ChrMode: int
          Mirror: NametableMirror
          RamPerm: byte[]
          Prg: byte[] }

    let initial (mirror: NametableMirror) : State =
        { Chr = Array.zeroCreate 6
          ChrMode = 0
          Mirror = mirror
          RamPerm = Array.zeroCreate 3
          Prg = Array.zeroCreate 3 }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr with
        | a when a >= 0x7EF0 && a <= 0x7EF5 ->
            let chr = Array.copy state.Chr
            chr.[a - 0x7EF0] <- value
            { state with Chr = chr }
        | 0x7EF6 ->
            { state with
                Mirror = (if value &&& 0x01uy = 0x01uy then Vertical else Horizontal)
                ChrMode = (int value &&& 0x02) >>> 1 }
        | a when a >= 0x7EF7 && a <= 0x7EF9 ->
            let perm = Array.copy state.RamPerm
            perm.[a - 0x7EF7] <- value
            { state with RamPerm = perm }
        | a when a >= 0x7EFA && a <= 0x7EFC ->
            let prg = Array.copy state.Prg
            prg.[a - 0x7EFA] <- value
            { state with Prg = prg }
        | _ -> state


    let private prgBank8 (state: State) (numBank8: int) (region: int) : int =
        if region < 3 then
            (int state.Prg.[region] >>> 2) % numBank8
        else
            numBank8 - 1

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let region = (int addr - 0x8000) / Bank8
        let bank8 = prgBank8 state numBank8 region
        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        Array.init 4 (fun region -> (prgBank8 state numBank8 region * Bank8) % cart.PrgRom.Length)


    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let num1k = max 1 (cart.ChrRom.Length / Chr1k)
        let page n = (n % num1k) * Chr1k
        let big i = int state.Chr.[i] &&& 0xFE
        let small i = int state.Chr.[i]

        let twoKb = [| page (big 0); page (big 0 + 1); page (big 1); page (big 1 + 1) |]

        let oneKb = [| page (small 2); page (small 3); page (small 4); page (small 5) |]

        if state.ChrMode = 0 then
            Array.append twoKb oneKb
        else
            Array.append oneKb twoKb

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let num1k = max 1 (cart.ChrRom.Length / Chr1k)
        let page n = (n % num1k) * Chr1k
        let big i = int state.Chr.[i] &&& 0xFE
        let small i = int state.Chr.[i]
        let twoKbAt = if state.ChrMode = 0 then 0 else 4
        let oneKbAt = if state.ChrMode = 0 then 4 else 0

        buf.[twoKbAt] <- page (big 0)
        buf.[twoKbAt + 1] <- page (big 0 + 1)
        buf.[twoKbAt + 2] <- page (big 1)
        buf.[twoKbAt + 3] <- page (big 1 + 1)

        for i in 0..3 do
            buf.[oneKbAt + i] <- page (small (i + 2))

    let mirrorMode (state: State) : NametableMirror = state.Mirror


    let ramRegion (addr: uint16) : int =
        let a = int addr

        if a >= 0x6000 && a <= 0x67FF then 0
        elif a >= 0x6800 && a <= 0x6FFF then 1
        elif a >= 0x7000 && a <= 0x73FF then 2
        else -1

    let ramUnlocked (state: State) (region: int) : bool =
        match region with
        | 0 -> state.RamPerm.[0] = 0xCAuy
        | 1 -> state.RamPerm.[1] = 0x69uy
        | 2 -> state.RamPerm.[2] = 0x84uy
        | _ -> false

    let ramIndex (addr: uint16) : int = int addr - 0x6000
