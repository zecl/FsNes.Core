namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

module Mapper5 =


    [<Literal>]
    let private Bank8 = 0x2000

    [<Literal>]
    let private Bank1 = 0x400

    type State =
        { PrgMode: int
          ChrMode: int
          ExRamMode: int
          PrgRamBank: int
          PrgBanks: byte[]
          ChrBanks: int[]
          ChrBgBanks: int[]
          ChrBgLast: bool
          ChrUpper: int
          NtMapping: byte
          FillTile: byte
          FillAttr: byte
          RamProtect1: byte
          RamProtect2: byte }

    let initial: State =
        { PrgMode = 3
          ChrMode = 3
          ExRamMode = 0
          PrgRamBank = 0
          PrgBanks = [| 0uy; 0uy; 0uy; 0xFFuy |]
          ChrBanks = Array.zeroCreate 8
          ChrBgBanks = Array.zeroCreate 4
          ChrBgLast = false
          ChrUpper = 0
          NtMapping = 0uy
          FillTile = 0uy
          FillAttr = 0uy
          RamProtect1 = 0uy
          RamProtect2 = 0uy }

    let chrBankOffsets (state: State) (cart: Cartridge) : int[] =
        let chrLen = max 1 cart.ChrRom.Length
        let up = state.ChrUpper <<< 8
        let bank i = up ||| state.ChrBanks.[i]

        let offs =
            match state.ChrMode with
            | 0 -> Array.init 8 (fun i -> bank 7 * 0x2000 + i * Bank1)
            | 1 -> Array.init 8 (fun i -> (if i < 4 then bank 3 else bank 7) * 0x1000 + (i &&& 3) * Bank1)
            | 2 -> Array.init 8 (fun i -> bank ((i / 2) * 2 + 1) * 0x800 + (i &&& 1) * Bank1)
            | _ -> Array.init 8 (fun i -> bank i * Bank1)

        offs |> Array.map (fun o -> o % chrLen)

    let chrBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let chrLen = max 1 cart.ChrRom.Length
        let up = state.ChrUpper <<< 8
        let bank i = up ||| state.ChrBanks.[i]

        for i in 0..7 do
            let off =
                match state.ChrMode with
                | 0 -> bank 7 * 0x2000 + i * Bank1
                | 1 -> (if i < 4 then bank 3 else bank 7) * 0x1000 + (i &&& 3) * Bank1
                | 2 -> bank ((i / 2) * 2 + 1) * 0x800 + (i &&& 1) * Bank1
                | _ -> bank i * Bank1

            buf.[i] <- off % chrLen

    let chrBgBankOffsetsInto (buf: int[]) (state: State) (cart: Cartridge) : unit =
        let chrLen = max 1 cart.ChrRom.Length
        let up = state.ChrUpper <<< 8
        let bank i = up ||| state.ChrBgBanks.[i]

        for i in 0..7 do
            let quarter = i &&& 3

            let off =
                match state.ChrMode with
                | 0 -> bank 3 * 0x2000 + i * Bank1
                | 1 -> bank 3 * 0x1000 + quarter * Bank1
                | 2 -> bank (quarter ||| 1) * 0x800 + (i &&& 1) * Bank1
                | _ -> bank quarter * Bank1

            buf.[i] <- off % chrLen

    let prgWindow (state: State) (w: int) : struct (bool * int) =
        let b = state.PrgBanks
        let bankOf (r: byte) = int r &&& 0x7F
        let isRomOf (r: byte) = r &&& 0x80uy <> 0uy

        match state.PrgMode with
        | 0 -> struct (true, (bankOf b.[3] &&& ~~~3) + w)
        | 1 ->
            if w < 2 then
                struct (isRomOf b.[1], (bankOf b.[1] &&& ~~~1) + w)
            else
                struct (true, (bankOf b.[3] &&& ~~~1) + (w - 2))
        | 2 ->
            match w with
            | 0
            | 1 -> struct (isRomOf b.[1], (bankOf b.[1] &&& ~~~1) + w)
            | 2 -> struct (isRomOf b.[2], bankOf b.[2])
            | _ -> struct (true, bankOf b.[3])
        | _ ->
            if w = 3 then
                struct (true, bankOf b.[3])
            else
                struct (isRomOf b.[w], bankOf b.[w])

    let cpuReadBus (state: State) (cart: Cartridge) (addr: uint16) (openBus: byte) : byte =
        let w = (int addr - 0x8000) / Bank8
        let struct (isRom, bank8) = prgWindow state w
        let off = int addr &&& 0x1FFF

        if isRom then
            let n = max 1 (cart.PrgRom.Length / Bank8)
            cart.PrgRom.[((bank8 % n) * Bank8 + off) % cart.PrgRom.Length]
        elif cart.PrgRam.Length = 0 then
            openBus
        else
            let n = max 1 (cart.PrgRam.Length / Bank8)
            cart.PrgRam.[((bank8 % n) * Bank8 + off) % cart.PrgRam.Length]

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        cpuReadBus state cart addr (byte (addr >>> 8))

    let prgWindows (state: State) : struct (bool * int)[] = Array.init 4 (prgWindow state)

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun w ->
            let struct (isRom, bank8) = prgWindow state w

            if isRom then
                let n = max 1 (cart.PrgRom.Length / Bank8)
                (bank8 % n) * Bank8
            else
                let n = max 1 (cart.PrgRam.Length / Bank8)
                (bank8 % n) * Bank8)

    let private romAt (state: State) (w: int) : bool =
        let struct (isRom, _) = prgWindow state w
        isRom

    let prgIsRomOnly (state: State) : bool =
        romAt state 0 && romAt state 1 && romAt state 2

    let ntSources (state: State) : int[] =
        Array.init 4 (fun i ->
            match (int state.NtMapping >>> (i * 2)) &&& 3 with
            | 0 -> -1
            | 1 -> -2
            | 2 -> -3
            | _ -> -4)

    let write (state: State) (addr: uint16) (value: byte) : State =
        match int addr with
        | 0x5100 -> { state with PrgMode = int value &&& 3 }
        | 0x5101 -> { state with ChrMode = int value &&& 3 }
        | 0x5102 ->
            { state with
                RamProtect1 = value &&& 3uy }
        | 0x5103 ->
            { state with
                RamProtect2 = value &&& 3uy }
        | 0x5104 ->
            { state with
                ExRamMode = int value &&& 3 }
        | 0x5105 -> { state with NtMapping = value }
        | 0x5106 -> { state with FillTile = value }
        | 0x5107 -> { state with FillAttr = value &&& 3uy }
        | 0x5113 ->
            { state with
                PrgRamBank = int value &&& 0x7F }
        | a when a >= 0x5114 && a <= 0x5117 ->
            let pb = Array.copy state.PrgBanks
            pb.[a - 0x5114] <- value
            { state with PrgBanks = pb }
        | a when a >= 0x5120 && a <= 0x5127 ->
            let cb = Array.copy state.ChrBanks
            cb.[a - 0x5120] <- int value

            { state with
                ChrBanks = cb
                ChrBgLast = false }
        | a when a >= 0x5128 && a <= 0x512B ->
            let cb = Array.copy state.ChrBgBanks
            cb.[a - 0x5128] <- int value

            { state with
                ChrBgBanks = cb
                ChrBgLast = true }
        | 0x5130 ->
            { state with
                ChrUpper = int value &&& 3 }
        | _ -> state

    let underSpriteSize (tall: bool) (state: State) : State =
        if state.ChrBgLast && not tall then
            { state with ChrBgLast = false }
        else
            state

    let connectBgChr (bus: PpuBus) (tall: bool) (state: State) (cart: Cartridge) : unit =
        if tall then
            chrBgBankOffsetsInto bus.BgChrBanksBuffer state cart

        bus.SplitBgChr(tall, tall && state.ChrBgLast)

    let prgRamWritable (state: State) : bool =
        state.RamProtect1 = 2uy && state.RamProtect2 = 1uy

    let isRendering (scanline: int) (renderingOn: bool) : bool =
        scanline >= 0 && scanline < 240 && renderingOn

    let mmc5StatusRead (scanline: int) (renderingOn: bool) : byte =
        if isRendering scanline renderingOn then 0x40uy else 0x00uy

    type ExRamCpuAccess =
        | WriteOnlyWhileRendering
        | ReadWrite
        | ReadOnly

    let exRamCpuAccess (mode: int) : ExRamCpuAccess =
        match mode &&& 0x03 with
        | 0b00
        | 0b01 -> WriteOnlyWhileRendering
        | 0b10 -> ReadWrite
        | _ -> ReadOnly

    let cpuCanWriteExRam (mode: int) (rendering: bool) : bool =
        match exRamCpuAccess mode with
        | WriteOnlyWhileRendering -> rendering
        | ReadWrite -> true
        | ReadOnly -> false
