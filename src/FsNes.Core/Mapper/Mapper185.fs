namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper185 =

    [<Literal>]
    let private Chr8 = 0x2000

    type State =
        { ChrBank: int
          ChrEnabled: bool
          LockedReads: int }

    let private chipSelectKey (cart: Cartridge) : int =
        match cart.Header.Submapper with
        | Some s when s >= 4 && s <= 7 -> s - 4
        | _ -> -1

    let private enables (key: int) (value: int) : bool = key < 0 || (value &&& 0x03) = key

    let create (cart: Cartridge) : State =
        let key = chipSelectKey cart

        { ChrBank = 0
          ChrEnabled = enables key 0
          LockedReads = if key < 0 then 2 else 0 }

    let write (state: State) (cart: Cartridge) (value: byte) : State =
        { state with
            ChrBank = int value
            ChrEnabled = enables (chipSelectKey cart) (int value) }

    let ppuDataRead (state: State) : State =
        if state.LockedReads > 0 then
            { state with
                LockedReads = state.LockedReads - 1 }
        else
            state

    let cpuRead (cart: Cartridge) (addr: uint16) : byte = Mapper0.cpuRead cart addr

    let prgBankOffsets (cart: Cartridge) : int[] = Mapper0.prgBankOffsets cart

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks
        Array.init 8 (fun i -> bank * Chr8 + i * 0x400)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let numBanks = max 1 (cart.ChrRom.Length / Chr8)
        let bank = ((state.ChrBank % numBanks) + numBanks) % numBanks

        for i in 0..7 do
            buf.[i] <- bank * Chr8 + i * 0x400

    let ppuDataLocked (state: State) : bool = state.LockedReads > 0

    let chrProtected (state: State) : bool = not state.ChrEnabled
