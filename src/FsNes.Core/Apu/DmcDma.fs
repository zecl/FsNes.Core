namespace FsNes.Core.Apu

module DmcDma =

    let port (addr: uint16) : int option =
        match addr with
        | 0x4016us -> Some 0
        | 0x4017us -> Some 1
        | _ -> None

    let conflict (haltedAddr: uint16) (dmaAddr: uint16) : uint16 option =
        if haltedAddr &&& 0xFFE0us = 0x4000us then
            Some(0x4000us ||| (dmaAddr &&& 0x001Fus))
        else
            None

    [<Literal>]
    let ExtraReads = 1

    let totalCycles (haltOnGet: bool) : int = if haltOnGet then 3 else 4
