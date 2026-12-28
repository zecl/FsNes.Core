namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge
open FsNes.Core.Ppu

module Mapper80 =

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    [<Literal>]
    let RamUnlock = 0xA3uy

    type State =
        { Prg: byte[]
          Chr2K: byte[]
          Chr1K: byte[]
          Mirror: NametableMirror
          RamPermission: byte }

    let initial (mirror: NametableMirror) : State =
        { Prg = Array.zeroCreate 3
          Chr2K = Array.zeroCreate 2
          Chr1K = Array.zeroCreate 4
          Mirror = mirror
          RamPermission = 0uy }

    let private setAt (arr: byte[]) (i: int) (v: byte) : byte[] =
        let a = Array.copy arr
        a.[i] <- v
        a

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr with
        | 0x7EF0 ->
            { state with
                Chr2K = setAt state.Chr2K 0 value }
        | 0x7EF1 ->
            { state with
                Chr2K = setAt state.Chr2K 1 value }
        | 0x7EF2 ->
            { state with
                Chr1K = setAt state.Chr1K 0 value }
        | 0x7EF3 ->
            { state with
                Chr1K = setAt state.Chr1K 1 value }
        | 0x7EF4 ->
            { state with
                Chr1K = setAt state.Chr1K 2 value }
        | 0x7EF5 ->
            { state with
                Chr1K = setAt state.Chr1K 3 value }
        | 0x7EF6
        | 0x7EF7 ->
            { state with
                Mirror = if value &&& 1uy = 1uy then Vertical else Horizontal }
        | 0x7EF8
        | 0x7EF9 -> { state with RamPermission = value }
        | 0x7EFA
        | 0x7EFB ->
            { state with
                Prg = setAt state.Prg 0 value }
        | 0x7EFC
        | 0x7EFD ->
            { state with
                Prg = setAt state.Prg 1 value }
        | 0x7EFE
        | 0x7EFF ->
            { state with
                Prg = setAt state.Prg 2 value }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1
        let region = (int addr - 0x8000) / Bank8

        let bank8 =
            match region with
            | 0 -> int state.Prg.[0] % numBank8
            | 1 -> int state.Prg.[1] % numBank8
            | 2 -> int state.Prg.[2] % numBank8
            | _ -> last

        cart.PrgRom.[(bank8 * Bank8 + (int addr &&& 0x1FFF)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let last = numBank8 - 1

        Array.init 4 (fun region ->
            let bank8 =
                match region with
                | 0 -> int state.Prg.[0] % numBank8
                | 1 -> int state.Prg.[1] % numBank8
                | 2 -> int state.Prg.[2] % numBank8
                | _ -> last

            (bank8 * Bank8) % cart.PrgRom.Length)

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let num1 = max 1 (cart.ChrRom.Length / Bank1)

        let page (p: int) = (p % num1) * Bank1

        let c0 = int state.Chr2K.[0]
        let c1 = int state.Chr2K.[1]

        [| page c0
           page (c0 + 1)
           page c1
           page (c1 + 1)
           page (int state.Chr1K.[0])
           page (int state.Chr1K.[1])
           page (int state.Chr1K.[2])
           page (int state.Chr1K.[3]) |]

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let num1 = max 1 (cart.ChrRom.Length / Bank1)
        let page (p: int) = (p % num1) * Bank1
        let c0 = int state.Chr2K.[0]
        let c1 = int state.Chr2K.[1]

        buf.[0] <- page c0
        buf.[1] <- page (c0 + 1)
        buf.[2] <- page c1
        buf.[3] <- page (c1 + 1)

        for i in 0..3 do
            buf.[i + 4] <- page (int state.Chr1K.[i])

    let mirror (state: State) : NametableMirror = state.Mirror

    let alternateNtSources (state: State) : int[] =
        let ciram (v: byte) = -((int v >>> 7) + 1)
        let top = ciram state.Chr2K.[0]
        let bottom = ciram state.Chr2K.[1]
        [| top; top; bottom; bottom |]

    let ramAccessible (state: State) : bool = state.RamPermission = RamUnlock

    let ramIndex (addr: uint16) : int = int addr &&& 0x7F
