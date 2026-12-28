namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module Mapper96 =

    [<Literal>]
    let private Bank32 = 0x8000

    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    [<Literal>]
    let private Bank4 = 0x1000

    [<Literal>]
    let ChrRamSize = 0x8000

    type State =
        { PrgBank: int
          OuterChr: int
          InnerChr: int
          LastAddr: int }

    let initial: State =
        { PrgBank = 0
          OuterChr = 0
          InnerChr = 0
          LastAddr = 0 }

    let write (state: State) (value: byte) : State =
        { state with
            PrgBank = int value &&& 0x03
            OuterChr = int value &&& 0x04 }

    let notifyAddress (state: State) (addr: uint16) : State =
        let a = int addr &&& 0x3FFF

        if (state.LastAddr &&& 0x3000) <> 0x2000 && (a &&& 0x3000) = 0x2000 then
            { state with
                InnerChr = (a >>> 8) &&& 0x03
                LastAddr = a }
        else
            { state with LastAddr = a }

    let notifyRenderLine (state: State) (ntAddr: uint16) : State =
        { notifyAddress { state with LastAddr = 0 } ntAddr with
            LastAddr = 0x1000 }

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let bank = state.PrgBank % numBank32
        cart.PrgRom.[(bank * Bank32 + (int addr - 0x8000)) % cart.PrgRom.Length]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        let numBank32 = max 1 (cart.PrgRom.Length / Bank32)
        let bank = state.PrgBank % numBank32
        Array.init 4 (fun r -> (bank * Bank32 + r * Bank8) % cart.PrgRom.Length)

    let chrBankOffsetsInto (buf: int[]) (state: State) : unit =
        let lo = (state.OuterChr ||| state.InnerChr) * Bank4
        let hi = (state.OuterChr ||| 0x03) * Bank4

        for i in 0..3 do
            buf.[i] <- lo + i * Bank1
            buf.[i + 4] <- hi + i * Bank1

    let chrBankOffsets (state: State) : int[] =
        let buf = Array.zeroCreate<int> 8
        chrBankOffsetsInto buf state
        buf

type Mapper96Unit() =

    let mutable state = Mapper96.initial

    member _.Write(value: byte) = state <- Mapper96.write state value

    member _.NotifyAddress(addr: uint16) : bool =
        let next = Mapper96.notifyAddress state addr
        let changed = next.InnerChr <> state.InnerChr
        state <- next
        changed

    member _.NotifyRenderLine(ntAddr: uint16) : bool =
        let next = Mapper96.notifyRenderLine state ntAddr
        let changed = next.InnerChr <> state.InnerChr
        state <- next
        changed

    member _.ChrBankOffsetsInto(buf: int[]) : unit = Mapper96.chrBankOffsetsInto buf state

    member _.State = state

    member _.Restore(s: Mapper96.State) = state <- s
