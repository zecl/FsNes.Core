namespace FsNes.Core.Cpu

open FsNes.Core
open FsNes.Core.Bus
#if !FABLE_COMPILER
open System.Runtime.CompilerServices
open System.Runtime.InteropServices
#endif

module QuietCpu =

    [<Literal>]
    let MaxCycles = 8

#if !FABLE_COMPILER
    let inline private raw (i: int) (a: byref<byte>) : byte =
        Unsafe.AddByteOffset(&a, unativeint (uint32 i))

    let inline private setRaw (i: int) (v: byte) (a: byref<byte>) : unit =
        Unsafe.AddByteOffset(&a, unativeint (uint32 i)) <- v

    let inline private fetch (at: nativeint) (prg: byref<byte>) : int = int (Unsafe.AddByteOffset(&prg, at))

    let inline private bankOf (pc: int) (map: byref<int>) : int = Unsafe.Add(&map, (pc >>> 13) &&& 3)

    let inline private inRange (ram: byte[]) (prg: byte[]) (map: int[]) (lowest: int) : bool =
        let last = prg.Length - 0x2000

        ram.Length >= 0x800
        && map.Length = 4
        && map.[0] >= lowest
        && map.[0] <= last
        && map.[1] >= lowest
        && map.[1] <= last
        && map.[2] >= lowest
        && map.[2] <= last
        && map.[3] >= lowest
        && map.[3] <= last
        && (map.[0] ||| map.[1] ||| map.[2] ||| map.[3]) &&& 0x1FFF = 0

    let inline private flagsToNz (p: byte) : int =
        (if p &&& StatusFlags.Z <> 0uy then 0 else 1)
        ||| (if p &&& StatusFlags.N <> 0uy then 0x100 else 0)

    let inline private packFlags (rest: int) (carry: int) (nz: int) : int =
        rest
        ||| carry
        ||| (if nz &&& 0xFF = 0 then 0x02 else 0)
        ||| (if nz &&& 0x180 <> 0 then 0x80 else 0)

    let inline private prgAt (prg: byref<byte>) (map: byref<int>) (a: int) : int =
        int (raw (bankOf a &map + (a &&& 0x1FFF)) &prg)

    let inline private readCart (bus: BusState) (ea: int) : int =
        let cart = &MemoryMarshal.GetArrayDataReference bus.CartridgeLive.PrgRam
        int (raw (bus.CartRamAt + (ea &&& 0x1FFF)) &cart)

    let inline private writeCart (bus: BusState) (ea: int) (v: int) : unit =
        let cart = &MemoryMarshal.GetArrayDataReference bus.CartridgeLive.PrgRam
        setRaw (bus.CartRamAt + (ea &&& 0x1FFF)) (byte v) &cart

    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let private readWindow (bus: BusState) (ea: int) : int =
        int (Mapper.Mapper.cpuReadBus bus.MapperLive bus.CartridgeLive (uint16 ea) 0uy)

    let inline private readAt
        (ram: byref<byte>)
        (prg: byref<byte>)
        (map: byref<int>)
        (bus: BusState)
        (cartFrom: int)
        (windows: bool)
        (ea: int)
        : int =
        if ea < 0x2000 then
            int (raw (ea &&& 0x7FF) &ram)
        elif ea >= 0x8000 then
            if windows && ea < bus.QuietRomFrom then
                readWindow bus ea
            else
                prgAt &prg &map ea
        elif ea >= cartFrom then
            readCart bus ea
        else
            -1

    let inline private poke (ram: byref<byte>) (bus: BusState) (slot: int) (v: int) : unit =
        if int (raw slot &ram) <> v then
            bus.IdleTaint <- bus.IdleTaint + 1
            setRaw slot (byte v) &ram

    let inline private readRam (ram: byref<byte>) (bus: BusState) (ea: int) : int =
        if ea < 0x2000 then
            int (raw (ea &&& 0x7FF) &ram)
        else
            readCart bus ea

    let inline private writeRam (ram: byref<byte>) (bus: BusState) (ea: int) (v: int) : unit =
        if ea < 0x2000 then
            poke &ram bus (ea &&& 0x7FF) v
        else
            bus.IdleTaint <- bus.IdleTaint + 1
            writeCart bus ea v

    let inline internal isZpWait (op: byte) : bool = op = 0xA5uy || op = 0xC5uy

    [<Literal>]
    let private OneStep = 0x10000

    [<Literal>]
    let private BudgetSpent = 0x80008000

    [<Literal>]
    let private CountdownTurn = 0x20005

    let inline private haltAt (at: nativeint) : nativeint = at - 0x80000000n

    let inline private countdowns (left: int) (budget: int) : int =
        min (left - 1) (min (budget >>> 17) ((budget &&& 0xFFFF) / 5))

    let inline private readyOn (ctx: CpuStepContext) (bus: BusState) (map: int[]) (lowest: int) : bool =
        let cpu = ctx.Cpu

        OpcodeTable.allBuiltIn ()
        && not cpu.NmiPending
        && not bus.Sync.LastNmi
        && cpu.IrqDelay = 0
        && (not cpu.IrqPending
            || (not cpu.IrqBypassMask && StatusFlags.isSet cpu.P StatusFlags.I))
        && not bus.Tap.Active
        && not bus.Cheats.Active
        && LanguagePrimitives.PhysicalEquality bus.PrgMapMapper bus.MapperLive
        && inRange bus.Ram bus.CartridgeLive.PrgRom map lowest
        && (bus.PrgMapBanks.Length <> 8
            || Mapper.Mapper.prgMapR67 bus.PrgMapBanks = bus.PrgMapR67)

    let private ready (ctx: CpuStepContext) (bus: BusState) : bool = readyOn ctx bus bus.PrgMap 0

    let inline private loop
        (windows: bool)
        (quietMap: int[])
        (ctx: CpuStepContext)
        (bus: BusState)
        (from: int)
        (limit: int)
        : int =
        let cpu = ctx.Cpu
        let ram = &MemoryMarshal.GetArrayDataReference bus.Ram
        let prg = &MemoryMarshal.GetArrayDataReference bus.CartridgeLive.PrgRom
        let map = &MemoryMarshal.GetArrayDataReference quietMap
        let cartFrom = bus.CartRamFrom
        let lagStart = bus.Lag
        let stepRoom = max -1 (min 0x7FFE (limit - from - 1))
        let lagRoom = max -1 (min 0x7FFF (bus.LagLimit - MaxCycles - lagStart))
        let start = stepRoom * OneStep + lagRoom
        let entry = int cpu.PC
        let mutable budget = start
        let mutable stopped = -1
        let mutable window = nativeint (bankOf entry &map)
        let mutable origin = (entry &&& 0xE000) - int window
        let mutable ip = nativeint (entry - origin)
        let mutable at = ip
        let mutable last = ip
        let mutable a = int cpu.A
        let mutable x = int cpu.X
        let mutable y = int cpu.Y
        let mutable sp = int cpu.SP
        let mutable carry = int (cpu.P &&& StatusFlags.C)
        let mutable nz = flagsToNz cpu.P
        let mutable rest = int (cpu.P &&& 0x7Cuy)

        while budget &&& BudgetSpent = 0 do
            if unativeint (ip - window) > 0x1FFDun then
                let pc = (int ip + origin) &&& 0xFFFF

                if
                    ip < -0x100000n
                    || pc < 0x8000
                    || pc &&& 0x1FFF > 0x1FFD
                    || windows && bankOf pc &map < 0
                then
                    stopped <- budget
                    budget <- BudgetSpent
                else
                    window <- nativeint (bankOf pc &map)
                    origin <- (pc &&& 0xE000) - int window
                    ip <- nativeint (pc - origin)
            else
                last <- at
                at <- ip
                let b1 = fetch (at + 1n) &prg
                let op = fetch at &prg

                match op with
                | 0x01 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        a <- a ||| m
                        nz <- a
                | 0x05 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    a <- a ||| m
                    nz <- a
                | 0x06 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    carry <- m >>> 7
                    let v = (m <<< 1) &&& 0xFF
                    nz <- v
                    poke &ram bus b1 v
                | 0x08 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 3)
                    poke &ram bus (0x100 + sp) (packFlags (rest ||| 0x30) carry nz)
                    sp <- (sp - 1) &&& 0xFF
                | 0x09 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    a <- a ||| m
                    nz <- a
                | 0x0A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    carry <- a >>> 7
                    a <- (a <<< 1) &&& 0xFF
                    nz <- a
                | 0x0D ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        a <- a ||| m
                        nz <- a
                | 0x0E ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        carry <- m >>> 7
                        let v = (m <<< 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0x10 ->
                    if nz &&& 0x180 = 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0x11 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        a <- a ||| m
                        nz <- a
                | 0x15 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    a <- a ||| m
                    nz <- a
                | 0x16 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    carry <- m >>> 7
                    let v = (m <<< 1) &&& 0xFF
                    nz <- v
                    poke &ram bus ea v
                | 0x18 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    carry <- 0
                | 0x19 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a ||| m
                        nz <- a
                | 0x1D ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a ||| m
                        nz <- a
                | 0x1E ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        carry <- m >>> 7
                        let v = (m <<< 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0x20 ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ret = (int at + origin + 2) &&& 0xFFFF
                    let top = 0x100 + sp
                    let below = 0x100 + ((sp - 1) &&& 0xFF)
                    ip <- nativeint (ea - origin)
                    budget <- budget - (OneStep + 6)

                    if int (raw top &ram) <> (ret >>> 8) || int (raw below &ram) <> (ret &&& 0xFF) then
                        bus.IdleTaint <- bus.IdleTaint + 1

                    setRaw top (byte (ret >>> 8)) &ram
                    setRaw below (byte ret) &ram
                    sp <- (sp - 2) &&& 0xFF
                | 0x21 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        a <- a &&& m
                        nz <- a
                | 0x24 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    rest <- (rest &&& 0x3C) ||| (m &&& 0x40)
                    nz <- (if a &&& m = 0 then 0 else 1) ||| ((m &&& 0x80) <<< 1)
                | 0x25 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    a <- a &&& m
                    nz <- a
                | 0x26 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    let v = ((m <<< 1) ||| carry) &&& 0xFF
                    carry <- m >>> 7
                    nz <- v
                    poke &ram bus b1 v
                | 0x29 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    a <- a &&& m
                    nz <- a
                | 0x2A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    let r = (a <<< 1) ||| carry
                    carry <- a >>> 7
                    a <- r &&& 0xFF
                    nz <- a
                | 0x2C ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        rest <- (rest &&& 0x3C) ||| (m &&& 0x40)
                        nz <- (if a &&& m = 0 then 0 else 1) ||| ((m &&& 0x80) <<< 1)
                | 0x2D ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        a <- a &&& m
                        nz <- a
                | 0x2E ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        let v = ((m <<< 1) ||| carry) &&& 0xFF
                        carry <- m >>> 7
                        nz <- v
                        writeRam &ram bus ea v
                | 0x30 ->
                    if nz &&& 0x180 <> 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0x31 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        a <- a &&& m
                        nz <- a
                | 0x35 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    a <- a &&& m
                    nz <- a
                | 0x36 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let v = ((m <<< 1) ||| carry) &&& 0xFF
                    carry <- m >>> 7
                    nz <- v
                    poke &ram bus ea v
                | 0x38 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    carry <- 1
                | 0x39 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a &&& m
                        nz <- a
                | 0x3D ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a &&& m
                        nz <- a
                | 0x3E ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        let v = ((m <<< 1) ||| carry) &&& 0xFF
                        carry <- m >>> 7
                        nz <- v
                        writeRam &ram bus ea v
                | 0x41 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        a <- a ^^^ m
                        nz <- a
                | 0x45 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    a <- a ^^^ m
                    nz <- a
                | 0x46 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    carry <- m &&& 1
                    let v = m >>> 1
                    nz <- v
                    poke &ram bus b1 v
                | 0x48 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 3)
                    poke &ram bus (0x100 + sp) a
                    sp <- (sp - 1) &&& 0xFF
                | 0x49 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    a <- a ^^^ m
                    nz <- a
                | 0x4A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    carry <- a &&& 1
                    a <- a >>> 1
                    nz <- a
                | 0x4C ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let target = nativeint (ea - origin)

                    if target = at then
                        ip <- haltAt at
                    else
                        ip <- target
                        budget <- budget - (OneStep + 3)
                | 0x4D ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        a <- a ^^^ m
                        nz <- a
                | 0x4E ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        carry <- m &&& 1
                        let v = m >>> 1
                        nz <- v
                        writeRam &ram bus ea v
                | 0x50 ->
                    if rest &&& 0x40 = 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0x51 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        a <- a ^^^ m
                        nz <- a
                | 0x55 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    a <- a ^^^ m
                    nz <- a
                | 0x56 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    carry <- m &&& 1
                    let v = m >>> 1
                    nz <- v
                    poke &ram bus ea v
                | 0x59 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a ^^^ m
                        nz <- a
                | 0x5D ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- a ^^^ m
                        nz <- a
                | 0x5E ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        carry <- m &&& 1
                        let v = m >>> 1
                        nz <- v
                        writeRam &ram bus ea v
                | 0x60 ->
                    let lo = int (raw (0x100 + ((sp + 1) &&& 0xFF)) &ram)
                    let hi = int (raw (0x100 + ((sp + 2) &&& 0xFF)) &ram)
                    let ret = lo ||| (hi <<< 8)

                    if Bus.isIo (uint16 ret) then
                        ip <- haltAt at
                    else
                        sp <- (sp + 2) &&& 0xFF
                        ip <- nativeint (((ret + 1) &&& 0xFFFF) - origin)
                        budget <- budget - (OneStep + 6)
                | 0x61 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        let r = a + m + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0x65 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    let r = a + m + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0x66 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    let v = (m >>> 1) ||| (carry <<< 7)
                    carry <- m &&& 1
                    nz <- v
                    poke &ram bus b1 v
                | 0x68 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 4)
                    sp <- (sp + 1) &&& 0xFF
                    a <- int (raw (0x100 + sp) &ram)
                    nz <- a
                | 0x69 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    let r = a + m + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0x6A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    let r = (a >>> 1) ||| (carry <<< 7)
                    carry <- a &&& 1
                    a <- r
                    nz <- a
                | 0x6C ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let high = (ea &&& 0xFF00) ||| ((ea + 1) &&& 0xFF)

                    if ea >= 0x8000 && not (windows && ea < bus.QuietRomFrom) then
                        ip <- nativeint ((prgAt &prg &map ea ||| (prgAt &prg &map high <<< 8)) - origin)
                        budget <- budget - (OneStep + 5)
                    elif ea < 0x2000 then
                        ip <-
                            nativeint (
                                (int (raw (ea &&& 0x7FF) &ram) ||| (int (raw (high &&& 0x7FF) &ram) <<< 8))
                                - origin
                            )

                        budget <- budget - (OneStep + 5)
                    else
                        ip <- haltAt at
                | 0x6D ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let r = a + m + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0x6E ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        let v = (m >>> 1) ||| (carry <<< 7)
                        carry <- m &&& 1
                        nz <- v
                        writeRam &ram bus ea v
                | 0x70 ->
                    if rest &&& 0x40 <> 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0x71 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        let r = a + m + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0x75 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let r = a + m + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0x76 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let v = (m >>> 1) ||| (carry <<< 7)
                    carry <- m &&& 1
                    nz <- v
                    poke &ram bus ea v
                | 0x79 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let r = a + m + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0x7D ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let r = a + m + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (m ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0x7E ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        let v = (m >>> 1) ||| (carry <<< 7)
                        carry <- m &&& 1
                        nz <- v
                        writeRam &ram bus ea v
                | 0x81 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    if ea < 0x2000 then
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot a
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea a
                    else
                        ip <- haltAt at
                | 0x84 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    poke &ram bus b1 y
                | 0x85 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    poke &ram bus b1 a
                | 0x86 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    poke &ram bus b1 x
                | 0x88 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    y <- (y - 1) &&& 0xFF
                    nz <- y
                | 0x8A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    a <- x
                    nz <- a
                | 0x8C ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea < 0x2000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot y
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea y
                    else
                        ip <- haltAt at
                | 0x8D ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea < 0x2000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot a
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea a
                    else
                        ip <- haltAt at
                | 0x8E ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea < 0x2000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot x
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea x
                    else
                        ip <- haltAt at
                | 0x90 ->
                    if carry = 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0x91 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF

                    if ea < 0x2000 then
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot a
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea a
                    else
                        ip <- haltAt at
                | 0x94 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    poke &ram bus ea y
                | 0x95 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    poke &ram bus ea a
                | 0x96 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + y) &&& 0xFF
                    poke &ram bus ea x
                | 0x98 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    a <- y
                    nz <- a
                | 0x99 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF

                    if ea < 0x2000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 5)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot a
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 5)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea a
                    else
                        ip <- haltAt at
                | 0x9A ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    sp <- x
                | 0x9D ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea < 0x2000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 5)
                        let slot = ea &&& 0x7FF
                        poke &ram bus slot a
                    elif ea >= cartFrom && ea < 0x8000 then
                        ip <- at + 3n
                        budget <- budget - (OneStep + 5)
                        bus.IdleTaint <- bus.IdleTaint + 1
                        writeCart bus ea a
                    else
                        ip <- haltAt at
                | 0xA0 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    y <- m
                    nz <- m
                | 0xA1 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        a <- m
                        nz <- m
                | 0xA2 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    x <- m
                    nz <- m
                | 0xA4 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    y <- m
                    nz <- m
                | 0xA5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    a <- m
                    nz <- m
                | 0xA6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    x <- m
                    nz <- m
                | 0xA8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    y <- a
                    nz <- a
                | 0xA9 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    a <- m
                    nz <- m
                | 0xAA ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    x <- a
                    nz <- a
                | 0xAC ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        y <- m
                        nz <- m
                | 0xAD ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        a <- m
                        nz <- m
                | 0xAE ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        x <- m
                        nz <- m
                | 0xB0 ->
                    if carry <> 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        ip <- target
                        budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0xB1 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        a <- m
                        nz <- m
                | 0xB4 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    y <- m
                    nz <- m
                | 0xB5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    a <- m
                    nz <- m
                | 0xB6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + y) &&& 0xFF
                    let m = int (raw ea &ram)
                    x <- m
                    nz <- m
                | 0xB8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    rest <- rest &&& 0x3C
                | 0xB9 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- m
                        nz <- m
                | 0xBA ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    x <- sp
                    nz <- x
                | 0xBC ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        y <- m
                        nz <- m
                | 0xBD ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        a <- m
                        nz <- m
                | 0xBE ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        x <- m
                        nz <- m
                | 0xC0 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    let r = y - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xC1 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        let r = a - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xC4 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    let r = y - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xC5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    let r = a - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xC6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    let v = (m - 1) &&& 0xFF
                    nz <- v
                    poke &ram bus b1 v
                | 0xC8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    y <- (y + 1) &&& 0xFF
                    nz <- y
                | 0xC9 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    let r = a - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xCA ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    x <- (x - 1) &&& 0xFF
                    nz <- x
                | 0xCC ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let r = y - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xCD ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let r = a - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xCE ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        let v = (m - 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0xD0 ->
                    if nz &&& 0xFF <> 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)
                        let crossed = int (target ^^^ next) &&& 0xFF00 <> 0

                        if b1 = 0xFC && at &&& 0x1FFFn >= 2n && isZpWait (byte (fetch (at - 2n) &prg)) then
                            ip <- haltAt at
                        else
                            ip <- target

                            if b1 = 0xFD && not crossed then
                                let back = fetch (at - 1n) &prg

                                if back = 0xCA then
                                    let n = max 0 (countdowns x budget)

                                    if n > 0 then
                                        x <- x - n
                                        nz <- x

                                    budget <- budget - (OneStep + 3 + n * CountdownTurn)
                                elif back = 0x88 then
                                    let n = max 0 (countdowns y budget)

                                    if n > 0 then
                                        y <- y - n
                                        nz <- y

                                    budget <- budget - (OneStep + 3 + n * CountdownTurn)
                                else
                                    budget <- budget - (OneStep + 3)
                            else
                                budget <- budget - (OneStep + (if crossed then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0xD1 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        let r = a - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xD5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let r = a - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xD6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let v = (m - 1) &&& 0xFF
                    nz <- v
                    poke &ram bus ea v
                | 0xD8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    rest <- rest &&& 0x74
                | 0xD9 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let r = a - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xDD ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let r = a - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xDE ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        let v = (m - 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0xE0 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    let r = x - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xE1 ->
                    let z = b1 + x

                    let ea = int (raw (z &&& 0xFF) &ram) ||| (int (raw ((z + 1) &&& 0xFF) &ram) <<< 8)

                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 6)
                        let inverted = m ^^^ 0xFF
                        let r = a + inverted + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0xE4 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    let r = x - m
                    carry <- (r >>> 31) + 1
                    nz <- r &&& 0xFF
                | 0xE5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 3)
                    let m = int (raw b1 &ram)
                    let inverted = m ^^^ 0xFF
                    let r = a + inverted + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0xE6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 5)
                    let m = int (raw b1 &ram)
                    let v = (m + 1) &&& 0xFF
                    nz <- v
                    poke &ram bus b1 v
                | 0xE8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    x <- (x + 1) &&& 0xFF
                    nz <- x
                | 0xE9 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 2)
                    let m = b1
                    let inverted = m ^^^ 0xFF
                    let r = a + inverted + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0xEA ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    ()
                | 0xEC ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let r = x - m
                        carry <- (r >>> 31) + 1
                        nz <- r &&& 0xFF
                | 0xED ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)
                        let inverted = m ^^^ 0xFF
                        let r = a + inverted + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0xEE ->
                    let ea = b1 ||| (fetch (at + 2n) &prg <<< 8)

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 6)
                        let m = readRam &ram bus ea
                        let v = (m + 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0xF0 ->
                    if nz &&& 0xFF = 0 then
                        let next = at + 2n
                        let target = next + nativeint (sbyte b1)

                        if b1 = 0xFC && at &&& 0x1FFFn >= 2n && isZpWait (byte (fetch (at - 2n) &prg)) then
                            ip <- haltAt at
                        else
                            ip <- target
                            budget <- budget - (OneStep + (if int (target ^^^ next) &&& 0xFF00 <> 0 then 4 else 3))
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 2)
                | 0xF1 ->
                    let start = int (raw b1 &ram) ||| (int (raw ((b1 + 1) &&& 0xFF) &ram) <<< 8)

                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 2n
                        budget <- budget - (OneStep + 5)

                        if crossed then
                            budget <- budget - 1

                        let inverted = m ^^^ 0xFF
                        let r = a + inverted + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0xF5 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 4)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let inverted = m ^^^ 0xFF
                    let r = a + inverted + carry
                    rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                    carry <- r >>> 8
                    a <- r &&& 0xFF
                    nz <- a
                | 0xF6 ->
                    ip <- at + 2n
                    budget <- budget - (OneStep + 6)
                    let ea = (b1 + x) &&& 0xFF
                    let m = int (raw ea &ram)
                    let v = (m + 1) &&& 0xFF
                    nz <- v
                    poke &ram bus ea v
                | 0xF8 ->
                    ip <- at + 1n
                    budget <- budget - (OneStep + 2)
                    rest <- rest ||| 0x08
                | 0xF9 ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + y) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let inverted = m ^^^ 0xFF
                        let r = a + inverted + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0xFD ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF
                    let crossed = (start ^^^ ea) &&& 0xFF00 <> 0
                    let m = readAt &ram &prg &map bus cartFrom windows ea

                    if m < 0 || crossed && ea &&& 0xFF00 = 0x8000 then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 4)

                        if crossed then
                            budget <- budget - 1

                        let inverted = m ^^^ 0xFF
                        let r = a + inverted + carry
                        rest <- (rest &&& 0x3C) ||| (((a ^^^ r) &&& (inverted ^^^ r) &&& 0x80) >>> 1)
                        carry <- r >>> 8
                        a <- r &&& 0xFF
                        nz <- a
                | 0xFE ->
                    let start = b1 ||| (fetch (at + 2n) &prg <<< 8)
                    let ea = (start + x) &&& 0xFFFF

                    if ea >= 0x2000 && (ea < cartFrom || ea >= 0x8000) then
                        ip <- haltAt at
                    else
                        ip <- at + 3n
                        budget <- budget - (OneStep + 7)
                        let m = readRam &ram bus ea
                        let v = (m + 1) &&& 0xFF
                        nz <- v
                        writeRam &ram bus ea v
                | 0x00
                | 0x02
                | 0x03
                | 0x04
                | 0x07
                | 0x0B
                | 0x0C
                | 0x0F
                | 0x12
                | 0x13
                | 0x14
                | 0x17
                | 0x1A -> ip <- haltAt at
                | 0x1B
                | 0x1C
                | 0x1F
                | 0x22
                | 0x23
                | 0x27
                | 0x28
                | 0x2B
                | 0x2F
                | 0x32
                | 0x33
                | 0x34
                | 0x37 -> ip <- haltAt at
                | 0x3A
                | 0x3B
                | 0x3C
                | 0x3F
                | 0x40
                | 0x42
                | 0x43
                | 0x44
                | 0x47
                | 0x4B
                | 0x4F
                | 0x52
                | 0x53 -> ip <- haltAt at
                | 0x54
                | 0x57
                | 0x58
                | 0x5A
                | 0x5B
                | 0x5C
                | 0x5F
                | 0x62
                | 0x63
                | 0x64
                | 0x67
                | 0x6B
                | 0x6F -> ip <- haltAt at
                | 0x72
                | 0x73
                | 0x74
                | 0x77
                | 0x78
                | 0x7A
                | 0x7B
                | 0x7C
                | 0x7F
                | 0x80
                | 0x82
                | 0x83
                | 0x87 -> ip <- haltAt at
                | 0x89
                | 0x8B
                | 0x8F
                | 0x92
                | 0x93
                | 0x97
                | 0x9B
                | 0x9C
                | 0x9E
                | 0x9F
                | 0xA3
                | 0xA7
                | 0xAB -> ip <- haltAt at
                | 0xAF
                | 0xB2
                | 0xB3
                | 0xB7
                | 0xBB
                | 0xBF
                | 0xC2
                | 0xC3
                | 0xC7
                | 0xCB
                | 0xCF
                | 0xD2
                | 0xD3 -> ip <- haltAt at
                | 0xD4
                | 0xD7
                | 0xDA
                | 0xDB
                | 0xDC
                | 0xDF
                | 0xE2
                | 0xE3
                | 0xE7
                | 0xEB
                | 0xEF
                | 0xF2
                | 0xF3 -> ip <- haltAt at
                | 0xF4
                | 0xF7
                | 0xFA
                | 0xFB
                | 0xFC
                | 0xFF -> ip <- haltAt at
                | _ -> ip <- haltAt at

        let left = if stopped >= 0 then stopped else budget
        let spent = start - left
        let steps = from + (spent >>> 16)
        let lag = spent &&& 0xFFFF

        if steps > from then
            let halted = ip < -0x100000n
            let pc = (int (if halted then at else ip) + origin) &&& 0xFFFF
            let done' = if halted then last else at
            cpu.A <- byte a
            cpu.X <- byte x
            cpu.Y <- byte y
            cpu.SP <- byte sp
            cpu.PC <- uint16 pc
            cpu.P <- byte (packFlags rest carry nz)
            cpu.Cycles <- cpu.Cycles + float lag
            let op = byte (fetch done' &prg)
            ctx.LastOpcode <- op
            bus.Lag <- lagStart + lag

            if pc < 0x8000 then
                bus.DataBus <-
                    if op &&& 0x1Fuy = 0x10uy then
                        byte (fetch (done' + 1n) &prg)
                    else
                        byte ((if op = 0x60uy then pc - 1 else pc) >>> 8)

        steps

    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let private runBesideRam (ctx: CpuStepContext) (bus: BusState) (from: int) (limit: int) : int =
        if
            readyOn ctx bus bus.QuietMap Mapper.Mapper.RamWindow
            && bus.QuietMap.[(int ctx.Cpu.PC >>> 13) &&& 3] >= 0
        then
            loop true bus.QuietMap ctx bus from limit
        else
            from

    let run (ctx: CpuStepContext) (bus: BusState) (from: int) (limit: int) : int =
        if ctx.Cpu.PC < 0x8000us then
            from
        elif ready ctx bus then
            loop false bus.PrgMap ctx bus from limit
        elif bus.QuietRomFrom > 0x8000 then
            runBesideRam ctx bus from limit
        else
            from

    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let spinWait (ctx: CpuStepContext) (bus: BusState) (room: int) : int =
        let cpu = ctx.Cpu
        let pc = int cpu.PC
        let low = pc &&& 0x1FFF

        if pc < 0x8000 || low < 2 || low > 0x1FFD || bus.PrgMap.Length <> 4 then
            0
        else
            let prg = bus.CartridgeLive.PrgRom
            let at = bus.PrgMap.[(pc >>> 13) &&& 3] + low
            let zero = StatusFlags.isSet cpu.P StatusFlags.Z

            if
                prg.[at + 1] <> 0xFCuy
                || not (isZpWait prg.[at - 2])
                || not (prg.[at] = 0xF0uy && zero || prg.[at] = 0xD0uy && not zero)
            then
                0
            else
                let turn = if ((pc + 2) ^^^ (pc - 2)) &&& 0xFF00 <> 0 then 7 else 6
                let turns = min (room / 2) ((bus.LagLimit - bus.Lag - MaxCycles) / turn)

                if turns <= 0 then
                    0
                else
                    bus.Lag <- bus.Lag + turns * turn
                    cpu.Cycles <- cpu.Cycles + float (turns * turn)
                    turns * 2

    [<Literal>]
    let private LoopReach = 24

    [<Literal>]
    let private AfterEvent = 16

    [<Literal>]
    let private ShortestTurns = 12

    [<Literal>]
    let LoopNotes = 256

    let private loopOp (op: int) : int =
        match op with
        | 0x18
        | 0x38 -> 0x21
        | 0x29
        | 0x69
        | 0xC9 -> 0x22
        | 0x24
        | 0x65
        | 0x85
        | 0xA5
        | 0xC5 -> 0x32
        | 0xE6 -> 0x52
        | 0x2C
        | 0xAD
        | 0xCD -> 0x43
        | _ -> 0

    let private loopHead (prg: byte[]) (at: int) : int =
        let mutable i = at
        let mutable head = -1

        while i >= 0 do
            let op = int prg.[i]

            if op = 0x4C || op &&& 0x1F = 0x10 then
                let back =
                    if op = 0x4C then
                        (int prg.[i + 1] ||| (int prg.[i + 2] <<< 8)) &&& 0x1FFF
                    else
                        (i &&& 0x1FFF) + 2 + int (sbyte prg.[i + 1])

                head <- (i &&& ~~~0x1FFF) + back
                i <- -1
            else
                let size = loopOp op

                i <-
                    if size = 0 || i - at > LoopReach || size = 0x43 && prg.[i + 2] >= 0x20uy then
                        -1
                    else
                        i + (size &&& 15)

        if head <= at && at - head < LoopReach then head else -1

    let private branchBit (op: int) : int =
        match op >>> 6 with
        | 0 -> 0x80
        | 1 -> 0x40
        | 2 -> 0x01
        | _ -> 0x02

    let private branchKnown (op: int) (known: int) : bool =
        op &&& 0x1F = 0x10 && known &&& branchBit op <> 0

    let private branchTaken (op: int) (flags: int) : bool =
        (flags &&& branchBit op <> 0) = (op &&& 0x20 <> 0)

    let private loopTurn (ram: byte[]) (prg: byte[]) (head: int) (pc: int) (a0: int) : int =
        let mutable cell = -1
        let mutable i = head
        let mutable size = loopOp (int prg.[i])

        while size <> 0 && i - head <= LoopReach do
            let op = prg.[i]

            if op = 0xE6uy || op = 0x85uy then
                let z = int prg.[i + 1]
                cell <- if cell < 0 || cell = z then z else 0x100

            i <- i + (size &&& 15)
            size <- loopOp (int prg.[i])

        let tail = i
        let last = int prg.[tail]
        let mutable ok = cell < 0x100
        let mutable period = 0
        let mutable a = a0
        let mutable follows = 0
        let mutable step = 0
        let mutable known = 0
        let mutable flags = 0
        let mutable usesEntry = false
        let mutable setsA = false
        i <- head

        while ok && i < tail do
            let op = int prg.[i]
            let size = loopOp op
            let b = int prg.[i + 1]

            let from =
                match size &&& 15 with
                | 3 ->
                    let ea = b ||| (int prg.[i + 2] <<< 8)
                    if ea < 0x2000 then ea &&& 0x7FF else -1
                | _ -> b

            let isCell = from = cell && (size = 0x32 || size = 0x43)

            let m =
                if from < 0 then 0
                elif size = 0x22 then b
                elif isCell then step
                else int ram.[from]

            ok <- from >= 0
            period <- period + (size >>> 4)
            i <- i + (size &&& 15)

            match op with
            | 0x18 ->
                known <- known ||| 1
                flags <- flags &&& ~~~1
            | 0x38 ->
                known <- known ||| 1
                flags <- flags ||| 1
            | 0xE6 ->
                step <- step + 1
                known <- known &&& ~~~0x82
            | 0xA5
            | 0xAD ->
                a <- m
                setsA <- true
                follows <- if isCell then 1 else 0
                known <- if isCell then known &&& ~~~0x82 else known ||| 0x82
                flags <- (flags &&& ~~~0x82) ||| (if m = 0 then 2 else 0) ||| (m &&& 0x80)
            | 0x85 ->
                ok <- follows = 1
                step <- a
            | 0x65
            | 0x69 ->
                ok <- setsA && known &&& 1 <> 0 && not (isCell && follows = 1)
                follows <- if isCell then 1 else follows
                a <- a + m + (flags &&& 1)
                known <- 0
            | _ ->
                usesEntry <- usesEntry || not setsA
                ok <- ok && follows = 0 && not isCell

                match op with
                | 0x29 ->
                    a <- a &&& m
                    setsA <- true
                    known <- known ||| 0x82
                    flags <- (flags &&& ~~~0x82) ||| (if a = 0 then 2 else 0) ||| (a &&& 0x80)
                | 0x24
                | 0x2C ->
                    known <- known ||| 0xC2
                    flags <- (flags &&& 1) ||| (if a &&& m = 0 then 2 else 0) ||| (m &&& 0xC0)
                | _ ->
                    let r = (a &&& 0xFF) - m
                    known <- known ||| 0x83

                    flags <-
                        (flags &&& 0x40)
                        ||| (if r >= 0 then 1 else 0)
                        ||| (if r &&& 0xFF = 0 then 2 else 0)
                        ||| (r &&& 0x80)

        let closes =
            if last = 0x4C then
                (int prg.[tail + 1] ||| (int prg.[tail + 2] <<< 8)) = pc
            else
                tail + 2 + int (sbyte prg.[tail + 1]) = head && branchTaken last flags

        if
            not ok
            || period = 0
            || usesEntry && setsA
            || last <> 0x4C && not (branchKnown last known)
        then
            -1
        elif not closes then
            0
        else
            let next = pc + tail + 2 - head

            let ending =
                if last <> 0x4C && (next ^^^ pc) &&& 0xFF00 <> 0 then
                    4
                else
                    3

            (period + ending) ||| ((step &&& 0xFF) <<< 8) ||| (max 0 cell <<< 16)

    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let skipLoop (ctx: CpuStepContext) (bus: BusState) (notes: int[]) : int =
        let cpu = ctx.Cpu
        let pc = int cpu.PC
        let low = pc &&& 0x1FFF

        if pc < 0x8000 || low < LoopReach || low > 0x1FC0 || bus.PrgMap.Length <> 4 then
            0
        else
            let prg = bus.CartridgeLive.PrgRom
            let at = bus.PrgMap.[(pc >>> 13) &&& 3] + low

            let slot = at &&& (LoopNotes - 1)
            let note = notes.[slot]

            let head =
                if note >>> 6 = at + 1 then
                    if note &&& 63 = 0 then -1 else at + 1 - (note &&& 63)
                elif at < low || at > prg.Length - 0x40 then
                    -1
                else
                    let head = loopHead prg at
                    notes.[slot] <- ((at + 1) <<< 6) ||| (if head < 0 then 0 else at + 1 - head)
                    head

            let room = bus.LagLimit - bus.Lag - MaxCycles

            if head < 0 || not (ready ctx bus) then
                0
            elif room < ShortestTurns then
                AfterEvent
            else
                let turn = loopTurn bus.Ram prg head (pc - at + head) (int cpu.A)

                if turn <= 0 then
                    if turn < 0 then
                        notes.[slot] <- (at + 1) <<< 6

                    0
                elif head <> at then
                    1
                else
                    let period = turn &&& 0xFF
                    let turns = room / period - 1

                    if turns > 0 then
                        let step = (turn >>> 8) &&& 0xFF

                        if step <> 0 then
                            let cell = turn >>> 16
                            bus.Ram.[cell] <- bus.Ram.[cell] + byte (turns * step)
                            bus.IdleTaint <- bus.IdleTaint + 1

                        bus.Lag <- bus.Lag + turns * period
                        cpu.Cycles <- cpu.Cycles + float (turns * period)

                    AfterEvent

    [<MethodImpl(MethodImplOptions.NoInlining)>]
    let storeRegister (ctx: CpuStepContext) (bus: BusState) : bool =
        let cpu = ctx.Cpu
        let pc = int cpu.PC
        let low = pc &&& 0x1FFF

        if pc < 0x8000 || low > 0x1FFD || bus.LagLimit - bus.Lag < 3 then
            false
        else
            let prg = bus.CartridgeLive.PrgRom
            let map = bus.PrgMap
            let bank = (pc >>> 13) &&& 3
            let at = if bank < map.Length then map.[bank] + low else -1

            if
                at < 0
                || at >= prg.Length - 2
                || (prg.[at + 2] &&& 0xE0uy <> 0x20uy
                    && prg.[at + 2] < 0x80uy
                    && (prg.[at + 2] <> 0x40uy || prg.[at + 1] > 0x0Fuy))
                || prg.[at] < 0x8Cuy
                || prg.[at] > 0x8Euy
                || cpu.IrqBypassMask
                || not (ready ctx bus)
            then
                false
            else
                let op = prg.[at]
                let address = uint16 prg.[at + 1] ||| (uint16 prg.[at + 2] <<< 8)

                let value =
                    if op = 0x8Duy then cpu.A
                    elif op = 0x8Euy then cpu.X
                    else cpu.Y

                if address >= 0x8000us then
                    if bus.LagLimit - bus.Lag >= MaxCycles && Bus.switchPrgOnly bus address value then
                        bus.Lag <- bus.Lag + 4
                        ctx.LastOpcode <- op
                        cpu.PC <- uint16 (pc + 3)
                        cpu.Cycles <- cpu.Cycles + 4.0
                        true
                    else
                        false
                else
                    bus.Lag <- bus.Lag + 3
                    bus.Sync.BusAccessCount <- 3
                    ctx.LastOpcode <- op
                    ctx.Resolution.Address <- address
                    ctx.Resolution.ExtraCycles <- 0
                    cpu.PC <- uint16 (pc + 3)
                    cpu.Cycles <- cpu.Cycles + 4.0
                    Bus.write bus address value |> ignore
                    true

#endif
