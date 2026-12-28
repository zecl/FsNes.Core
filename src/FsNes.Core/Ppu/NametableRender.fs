namespace FsNes.Core.Ppu

module NametableRender =

    [<Literal>]
    let Width = 512

    [<Literal>]
    let Height = 480

    let private ntBases = [| 0x2000us; 0x2400us; 0x2800us; 0x2C00us |]

    let rowSources (vOfLine: int -> int) : int[] =
        let src = Array.create (4 * 240) -1

        let fill (flip: int) =
            for line in 0..239 do
                let v = vOfLine line

                if v >= 0 then
                    let nt = (v >>> 10) &&& 3
                    let y = ((v >>> 5) &&& 31) * 8 + ((v >>> 12) &&& 7)

                    if y < 240 then
                        let target = nt ^^^ flip

                        if src.[target * 240 + y] < 0 then
                            src.[target * 240 + y] <- line

        for flip in [ 0; 1; 2; 3 ] do
            fill flip

        src

    let Unreliable = 0x80uy

    let inline private put (img: byte[]) (paletteRam: byte[]) (bg: byte) (pal: int) (bit: int) (i: int) =
        img.[i] <-
            if bit = 0 then
                bg
            else
                paletteRam.[pal * 4 + bit] &&& 0x3Fuy

    let private compose (peek: uint16 -> byte) (ctrl: byte) (paletteRam: byte[]) (lines: PpuBus option) : byte[] =
        let img = Array.zeroCreate (Width * Height)
        let patBase = if ctrl &&& 0x10uy <> 0uy then 0x1000us else 0x0000us
        let bg = paletteRam.[0] &&& 0x3Fuy

        let vs =
            match lines with
            | Some bus -> Array.init 240 bus.CapturedV
            | None -> Array.create 240 -1

        let rows =
            match lines with
            | Some _ -> rowSources (fun l -> vs.[l])
            | None -> Array.create (4 * 240) -1

        for nt in 0..3 do
            let baseAddr = ntBases.[nt]
            let originX = (nt % 2) * 256
            let originY = (nt / 2) * 240

            for tileY in 0..29 do
                for tileX in 0..31 do
                    let pos = tileY * 32 + tileX
                    let attrPos = 0x3C0 + (tileY / 4) * 8 + (tileX / 4)
                    let shift = ((tileY &&& 2) <<< 1) ||| (tileX &&& 2)

                    for fineY in 0..7 do
                        let rowStart = (originY + tileY * 8 + fineY) * Width + originX + tileX * 8
                        let line = rows.[nt * 240 + tileY * 8 + fineY]

                        let fetched =
                            match lines with
                            | Some bus when line >= 0 && bus.HasFetched line ->
                                let v = vs.[line]
                                let nt0 = (v >>> 10) &&& 3
                                let cx0 = v &&& 31
                                let k = (tileX - cx0 + 32) % 32

                                let same fnt =
                                    bus.CapturedNtSlot(line, fnt) = bus.CapturedNtSlot(line, nt)

                                if same (if cx0 + k < 32 then nt0 else nt0 ^^^ 1) then k * 8
                                elif k = 0 && same (nt0 ^^^ 1) then 32 * 8
                                else -1
                            | _ -> -1

                        match lines with
                        | Some bus when fetched >= 0 ->
                            for fineX in 0..7 do
                                let bit = int (bus.FetchedColorBit(line, fetched + fineX))

                                put
                                    img
                                    paletteRam
                                    bg
                                    (int (bus.FetchedPal(line, fetched + fineX)))
                                    bit
                                    (rowStart + fineX)
                        | _ ->
                            let pal, lo, hi, mark =
                                match lines with
                                | Some bus when line >= 0 ->
                                    let tile = bus.PeekNtCaptured(line, baseAddr + uint16 pos)

                                    if bus.CapturedExGraphics line then
                                        let ex = bus.ExRamAttr(uint16 pos)

                                        int (ex >>> 6),
                                        int (bus.ExAttrPattern(ex, tile, fineY, 0)),
                                        int (bus.ExAttrPattern(ex, tile, fineY, 1)),
                                        Unreliable
                                    else
                                        let attr = bus.PeekNtCaptured(line, baseAddr + uint16 attrPos)
                                        let a = bus.CapturedBgBase line + uint16 (int tile * 16 + fineY)

                                        int (attr >>> shift) &&& 3,
                                        int (bus.PeekCaptured(line, a)),
                                        int (bus.PeekCaptured(line, a + 8us)),
                                        0uy
                                | _ ->
                                    let tile = peek (baseAddr + uint16 pos)
                                    let attr = peek (baseAddr + uint16 attrPos)
                                    let a = patBase + uint16 (int tile * 16 + fineY)
                                    int (attr >>> shift) &&& 3, int (peek a), int (peek (a + 8us)), 0uy

                            for fineX in 0..7 do
                                let b = 7 - fineX
                                let bit = (((hi >>> b) &&& 1) <<< 1) ||| ((lo >>> b) &&& 1)
                                put img paletteRam bg pal bit (rowStart + fineX)
                                img.[rowStart + fineX] <- img.[rowStart + fineX] ||| mark

        img

    let composeNametable (peek: uint16 -> byte) (ctrl: byte) (paletteRam: byte[]) : byte[] =
        compose peek ctrl paletteRam None

    let composeFromLines (bus: PpuBus) (ctrl: byte) (paletteRam: byte[]) : byte[] =
        compose bus.PeekBg ctrl paletteRam (Some bus)

    let scrollRect (scrollX: byte) (scrollY: byte) (ctrl: byte) : int * int * int * int =
        let ntX = int (ctrl &&& 0x01uy)
        let ntY = int ((ctrl >>> 1) &&& 0x01uy)
        int scrollX, int scrollY, ntX, ntY
