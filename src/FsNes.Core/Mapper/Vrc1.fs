namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Vrc1 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Chr4 = 0x1000

    type State =
        { Prg8000: int
          PrgA000: int
          PrgC000: int
          Chr0: int
          Chr1: int
          Mirror: NametableMirror }

    let initial: State =
        { Prg8000 = 0
          PrgA000 = 0
          PrgC000 = 0
          Chr0 = 0
          Chr1 = 0
          Mirror = Vertical }

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr &&& 0xF000 with
        | 0x8000 ->
            { state with
                Prg8000 = int value &&& 0x0F }
        | 0xA000 ->
            { state with
                PrgA000 = int value &&& 0x0F }
        | 0xC000 ->
            { state with
                PrgC000 = int value &&& 0x0F }
        | 0x9000 ->
            { state with
                Mirror = (if int value &&& 0x01 <> 0 then Horizontal else Vertical)
                Chr0 = (state.Chr0 &&& 0x0F) ||| (((int value >>> 1) &&& 1) <<< 4)
                Chr1 = (state.Chr1 &&& 0x0F) ||| (((int value >>> 2) &&& 1) <<< 4) }
        | 0xE000 ->
            { state with
                Chr0 = (state.Chr0 &&& 0x10) ||| (int value &&& 0x0F) }
        | 0xF000 ->
            { state with
                Chr1 = (state.Chr1 &&& 0x10) ||| (int value &&& 0x0F) }
        | _ -> state

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)
        let a = int addr

        let bank =
            if a < 0xA000 then state.Prg8000
            elif a < 0xC000 then state.PrgA000
            elif a < 0xE000 then state.PrgC000
            else numBank8 - 1

        let offset = (bank % numBank8) * Bank8 + (a &&& 0x1FFF)
        cart.PrgRom.[offset % cart.PrgRom.Length]

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank4 = max 1 (cart.ChrRom.Length / Chr4)
        let b0 = ((state.Chr0 % numBank4) + numBank4) % numBank4
        let b1 = ((state.Chr1 % numBank4) + numBank4) % numBank4

        Array.init 8 (fun i ->
            if i < 4 then
                b0 * Chr4 + i * 0x400
            else
                b1 * Chr4 + (i - 4) * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBank4 = max 1 (cart.ChrRom.Length / Chr4)
        let b0 = ((state.Chr0 % numBank4) + numBank4) % numBank4
        let b1 = ((state.Chr1 % numBank4) + numBank4) % numBank4

        for i in 0..3 do
            buf.[i] <- b0 * Chr4 + i * 0x400
            buf.[i + 4] <- b1 * Chr4 + i * 0x400

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank8 = max 1 (cart.PrgRom.Length / Bank8)

        [| state.Prg8000 % numBank8
           state.PrgA000 % numBank8
           state.PrgC000 % numBank8
           numBank8 - 1 |]
        |> Array.map (fun b -> (b * Bank8) % cart.PrgRom.Length)

    let mirror (state: State) : NametableMirror = state.Mirror
