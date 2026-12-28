namespace FsNes.Core.Ppu

open FsNes.Core

type NametableMirror =
    | Horizontal
    | Vertical
    | SingleScreenLower
    | SingleScreenUpper

type PpuMemory(initialMirror: NametableMirror) =
#if FABLE_COMPILER
    let vram = Array.zeroCreate<byte> 2048
#else
    let vram = Array.zeroCreate<byte> (2048 + 4 * 0x400)
#endif

    let palette: byte[] =
        [| 0x09uy
           0x01uy
           0x00uy
           0x01uy
           0x00uy
           0x02uy
           0x02uy
           0x0Duy
           0x08uy
           0x10uy
           0x08uy
           0x24uy
           0x00uy
           0x00uy
           0x04uy
           0x2Cuy
           0x09uy
           0x01uy
           0x34uy
           0x03uy
           0x00uy
           0x04uy
           0x00uy
           0x14uy
           0x08uy
           0x3Auy
           0x00uy
           0x02uy
           0x00uy
           0x20uy
           0x2Cuy
           0x08uy |]

    let mutable mirror = initialMirror

    let ntBank = Array.zeroCreate<int> 4

#if !FABLE_COMPILER
    let romPages = Array.create 4 -1
    let ntTables = Array.zeroCreate<int> 2
    let mutable ntOwn = false

    let keyOf (slot: int) =
        let bank = ntBank.[slot]
        if bank < 2 then bank else (romPages.[slot] + 1) <<< 1

    let keepTables () =
        for i in 0..1 do
            let left, right = keyOf (i * 2), keyOf (i * 2 + 1)

            ntTables.[i] <-
                (left &&& 1)
                ||| ((right &&& 1) <<< 1)
                ||| ((left >>> 1) <<< 2)
                ||| ((right >>> 1) <<< 17)
#endif

#if !FABLE_COMPILER
    let bgTileCache = Array.zeroCreate<uint64> 4096
    let mutable ntGen = 1
    let mutable ntChanges = 0L
    let staleTiles = Array.zeroCreate<uint64> 32

    let bumpNt () =
        ntChanges <- ntChanges + 1L

        if ntGen = System.Int32.MaxValue then
            System.Array.Clear bgTileCache
            ntGen <- 1
        else
            ntGen <- ntGen + 1

    let staleTile (i: int) =
        let bank = (i >>> 5) &&& 32
        let row = (i >>> 5) &&& 31
        staleTiles.[row] <- staleTiles.[row] ||| (1UL <<< (bank + (i &&& 31)))

        if i &&& 0x3FF >= 0x3C0 then
            let tiles = 0xFUL <<< (bank + ((i &&& 7) <<< 2))
            let top = (i >>> 1) &&& 0x1C

            for row in top .. top + 3 do
                staleTiles.[row] <- staleTiles.[row] ||| tiles

    let writeVram (i: int) (value: byte) =
        if vram.[i] <> value then
            vram.[i] <- value
            staleTile i
            bumpNt ()
#endif

    let applyMirror (m: NametableMirror) =
        match m with
        | Horizontal ->
            ntBank.[0] <- 0
            ntBank.[1] <- 0
            ntBank.[2] <- 1
            ntBank.[3] <- 1
        | Vertical ->
            ntBank.[0] <- 0
            ntBank.[1] <- 1
            ntBank.[2] <- 0
            ntBank.[3] <- 1
        | SingleScreenLower ->
            ntBank.[0] <- 0
            ntBank.[1] <- 0
            ntBank.[2] <- 0
            ntBank.[3] <- 0
        | SingleScreenUpper ->
            ntBank.[0] <- 1
            ntBank.[1] <- 1
            ntBank.[2] <- 1
            ntBank.[3] <- 1

#if !FABLE_COMPILER
        keepTables ()
#endif

    do applyMirror initialMirror

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let nametableIndex (addr: uint16) =
        let a = int (addr &&& 0x0FFFus)
        let nt = (a >>> 10) &&& 3
        FastArray.itemUnchecked nt ntBank * 0x400 + (a &&& 0x3FF)

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let paletteIndex (addr: uint16) =
        let a = int (addr &&& 0x1Fus)
        if a &&& 0x13 = 0x10 then a &&& 0x0F else a

    member _.SetMirror(m: NametableMirror) =
#if FABLE_COMPILER
        mirror <- m
        applyMirror m
#else
        if not (obj.ReferenceEquals(m, mirror)) then
            mirror <- m

            if not ntOwn then
                applyMirror m
                bumpNt ()

    member internal _.SetNtSources(sources: int[], rom: byte[]) : unit =
        let mutable changed = false

        for slot in 0..3 do
            let src = sources.[slot]
            let bank = if src < 0 then -src - 1 else 2 + slot

            if ntBank.[slot] <> bank then
                ntBank.[slot] <- bank
                changed <- true

            if src >= 0 && romPages.[slot] <> (src >>> 10) then
                System.Array.Copy(rom, src, vram, bank * 0x400, 0x400)
                romPages.[slot] <- src >>> 10
                changed <- true

        ntOwn <- true

        if changed then
            keepTables ()
            bumpNt ()

    member internal _.FollowMirror() : unit =
        if ntOwn then
            ntOwn <- false
            applyMirror mirror
            bumpNt ()

    member internal _.NtTables = ntTables
#endif

    member _.Mirror = mirror

    member _.NtBankOf(slot: int) =
        FastArray.itemUnchecked (slot &&& 3) ntBank

    member _.SnapshotVram() : byte[] = Array.sub vram 0 2048

    member _.SnapshotVramInto(dst: byte[]) : byte[] =
        if dst.Length = 2048 then
            Array.blit vram 0 dst 0 2048
            dst
        else
            Array.sub vram 0 2048

    member _.SnapshotPalette() : byte[] = Array.copy palette

    member _.LoadVram(src: byte[]) =
        Array.blit src 0 vram 0 (min src.Length 2048)
#if !FABLE_COMPILER
        System.Array.Fill(staleTiles, System.UInt64.MaxValue)
        bumpNt ()
#endif

    member _.LoadPalette(src: byte[]) =
        Array.blit src 0 palette 0 (min src.Length palette.Length)

    member _.ReadNtBank(bank: int, offset: int) : byte = vram.[bank * 0x400 + offset]

#if !FABLE_COMPILER
    member _.PaletteRam = palette

    member _.FillBgColors(dst: uint32[], colors: uint32[]) =
        if
            colors.Length >= 64
            && dst.Length >= 32
            && not (obj.ReferenceEquals(dst, colors))
        then
            let src = System.ReadOnlySpan<byte>(palette, 0, 32)
            let c = System.ReadOnlySpan<uint32>(colors, 0, 64)
            let d = System.Span<uint32>(dst, 0, 32)

            let shared0 = c.[int src.[0x00] &&& 0x3F]
            d.[0x00] <- shared0
            d.[0x01] <- c.[int src.[0x01] &&& 0x3F]
            d.[0x02] <- c.[int src.[0x02] &&& 0x3F]
            d.[0x03] <- c.[int src.[0x03] &&& 0x3F]
            d.[0x10] <- shared0
            d.[0x11] <- c.[int src.[0x11] &&& 0x3F]
            d.[0x12] <- c.[int src.[0x12] &&& 0x3F]
            d.[0x13] <- c.[int src.[0x13] &&& 0x3F]

            let shared1 = c.[int src.[0x04] &&& 0x3F]
            d.[0x04] <- shared1
            d.[0x05] <- c.[int src.[0x05] &&& 0x3F]
            d.[0x06] <- c.[int src.[0x06] &&& 0x3F]
            d.[0x07] <- c.[int src.[0x07] &&& 0x3F]
            d.[0x14] <- shared1
            d.[0x15] <- c.[int src.[0x15] &&& 0x3F]
            d.[0x16] <- c.[int src.[0x16] &&& 0x3F]
            d.[0x17] <- c.[int src.[0x17] &&& 0x3F]

            let shared2 = c.[int src.[0x08] &&& 0x3F]
            d.[0x08] <- shared2
            d.[0x09] <- c.[int src.[0x09] &&& 0x3F]
            d.[0x0A] <- c.[int src.[0x0A] &&& 0x3F]
            d.[0x0B] <- c.[int src.[0x0B] &&& 0x3F]
            d.[0x18] <- shared2
            d.[0x19] <- c.[int src.[0x19] &&& 0x3F]
            d.[0x1A] <- c.[int src.[0x1A] &&& 0x3F]
            d.[0x1B] <- c.[int src.[0x1B] &&& 0x3F]

            let shared3 = c.[int src.[0x0C] &&& 0x3F]
            d.[0x0C] <- shared3
            d.[0x0D] <- c.[int src.[0x0D] &&& 0x3F]
            d.[0x0E] <- c.[int src.[0x0E] &&& 0x3F]
            d.[0x0F] <- c.[int src.[0x0F] &&& 0x3F]
            d.[0x1C] <- shared3
            d.[0x1D] <- c.[int src.[0x1D] &&& 0x3F]
            d.[0x1E] <- c.[int src.[0x1E] &&& 0x3F]
            d.[0x1F] <- c.[int src.[0x1F] &&& 0x3F]
        else
            for i in 0..31 do
                dst.[i] <- colors.[int palette.[paletteIndex (uint16 i)] &&& 0x3F]

#endif

    member _.WriteNtBank(bank: int, offset: int, value: byte) =
#if FABLE_COMPILER
        vram.[bank * 0x400 + offset] <- value
#else
        writeVram (bank * 0x400 + offset) value
#endif

#if !FABLE_COMPILER
    member _.Vram = vram

    member _.NtBanks = ntBank

    member internal _.BgTileCache = bgTileCache

    member internal _.NtGen = ntGen

    member internal _.NtChanges = ntChanges

    member internal _.StaleTiles = staleTiles

#endif

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    member _.Read(addr: uint16) =
        let a = addr &&& 0x3FFFus

        match a with
        | x when x >= 0x3F00us -> FastArray.itemUnchecked (paletteIndex x) palette
        | x when x >= 0x2000us -> FastArray.itemUnchecked (nametableIndex x) vram
        | _ -> 0uy

    member _.Write(addr: uint16, value: byte) =
        let a = addr &&& 0x3FFFus

        match a with
        | x when x >= 0x3F00us -> palette.[paletteIndex x] <- value
        | x when x >= 0x2000us ->
#if FABLE_COMPILER
            vram.[nametableIndex x] <- value
#else
            writeVram (nametableIndex x) value
#endif
        | _ -> ()
