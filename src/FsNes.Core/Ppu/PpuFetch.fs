namespace FsNes.Core.Ppu

module PpuFetch =

    [<Literal>]
    let private BufferDelay = 6

    [<Literal>]
    let private LineDots = 341

    let private shiftCoarseX (v: uint16) (tiles: int) : uint16 =
        let x = ((((int v >>> 5) &&& 0x20) ||| (int v &&& 0x1F)) + tiles) &&& 0x3F
        (v &&& ~~~0x041Fus) ||| uint16 (((x &&& 0x20) <<< 5) ||| (x &&& 0x1F))

    let private backgroundAddr (state: PpuState) (bus: PpuBus) (v: uint16) (step: int) : uint16 =
        match step with
        | 0 -> PpuBackground.nametableAddr v
        | 1 -> PpuBackground.attributeAddr v
        | _ ->
            let tile = bus.Peek(PpuBackground.nametableAddr v)
            let row = int (v >>> 12) &&& 7
            PpuBackground.patternRowAddr state.Ctrl tile row (step - 2)

    let private spriteAddr (state: PpuState) (slot: int) (plane: int) : uint16 =
        let height = PpuSprites.spriteHeight state.Ctrl
        let y = PpuSprites.pickedByte state slot PpuSprites.OamY
        let tile = PpuSprites.pickedByte state slot PpuSprites.OamTile
        let attrs = PpuSprites.pickedByte state slot PpuSprites.OamAttr
        let row = (state.Scanline - int y) &&& (height - 1)

        let row =
            if attrs &&& PpuSprites.AttrFlipV <> 0uy then
                height - 1 - row
            else
                row

        PpuSprites.spritePatternAddr state.Ctrl tile row plane

    let private tileAt (dot: int) : int = (dot - 1) / 8 + 2

    let private stepAt (dot: int) : int = ((dot - 1) >>> 1) &&& 3

    let private scrollAt (state: PpuState) (tile: int) : uint16 =
        if state.BgFetchTile >= 0 then
            shiftCoarseX state.BgFetchV (tile - state.BgFetchTile)
        else
            shiftCoarseX (PpuBackground.copyHorizontal state.V state.T) tile

    let private addressAt (state: PpuState) (bus: PpuBus) (dot: int) : uint16 =
        let reset = PpuBackground.copyHorizontal state.V state.T
        let step = stepAt dot

        if dot <= 258 then
            backgroundAddr state bus (scrollAt state (tileAt dot)) step
        elif dot <= 320 then
            if step < 2 then
                backgroundAddr state bus reset 0
            else
                spriteAddr state ((dot - 257) / 8) (step - 2)
        elif dot <= 336 then
            backgroundAddr state bus (shiftCoarseX reset ((dot - 321) / 8)) step
        else
            backgroundAddr state bus (shiftCoarseX reset 2) 0

    let private peekAt (bus: PpuBus) (dot: int) (address: uint16) : byte =
        if dot > 258 && dot <= 320 && stepAt dot >= 2 then
            bus.Peek address
        else
            bus.PeekBg address

    let private byteAt (state: PpuState) (bus: PpuBus) (dot: int) : byte =
        let address = addressAt state bus dot

        if dot &&& 1 = 0 then
            peekAt bus dot address
        else
            let latched = peekAt bus (dot - 1) (addressAt state bus (dot - 1))
            peekAt bus dot ((address &&& 0x3F00us) ||| uint16 latched)

    let intoReadBuffer (state: PpuState) (bus: PpuBus) : int =
        let dot = state.Cycle + BufferDelay

        if not (PpuState.isRendering state) then -1
        elif dot < LineDots then int (byteAt state bus dot)
        elif state.Scanline = PpuState.VBlankScanline - 2 then -1
        else int (byteAt state bus (dot - LineDots))

    let disturbPattern (state: PpuState) (bus: PpuBus) (value: byte) : unit =
        let dot = state.Cycle + BufferDelay
        let tile = tileAt dot
        let step = stepAt dot

        if
            dot &&& 1 = 1
            && step >= 2
            && tile <= 32
            && state.BgFetchTile >= 0
            && not bus.ExGraphics
        then
            let v = scrollAt state tile

            let lo =
                if step = 2 then
                    value
                else
                    bus.PeekBg(backgroundAddr state bus v 2)

            let hi =
                if step = 3 then
                    value
                else
                    bus.PeekBg(backgroundAddr state bus v 3)

            let pal = PpuBackground.attributePalette v (bus.Peek(PpuBackground.attributeAddr v))
            PpuBgLine.storeTile state tile pal lo hi
            state.BgFetchTile <- tile + 1
            state.BgFetchV <- PpuBackground.incrementCoarseX v
