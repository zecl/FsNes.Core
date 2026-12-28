namespace FsNes.Core.Ppu

#if FABLE_COMPILER
open FsNes.Core

module PpuBgLine =

    let fillPalette (state: PpuState) (bus: PpuBus) : unit =
        for i in 0..31 do
            state.BgPalBuf.[i] <- FastArray.itemUnchecked (int (bus.Read(0x3F00us + uint16 i)) &&& 0x3F) bus.Palette

    let storeTile (state: PpuState) (tile: int) (pal: byte) (lo: byte) (hi: byte) : unit =
        for bit in 0..7 do
            let shift = 7 - bit
            let colorBit = ((int lo >>> shift) &&& 1) ||| (((int hi >>> shift) &&& 1) <<< 1)
            state.BgSrcColorBit.[tile * 8 + bit] <- byte colorBit
            state.BgSrcPal.[tile * 8 + bit] <- pal

    let internal fetchTiles (_: PpuState) (_: PpuBus) (_: uint16) (_: int) (_: int) (_: uint16) : int = -1

    let internal fetchRow (_: PpuState) (_: PpuBus) (_: uint16) : int = -1

    let internal joinRow (_: PpuState) (_: PpuBus) (next: uint16) : int = int next

    let internal rowNext (_: PpuBus) (row: int) : uint16 = uint16 row

    let internal fillBackdrop (state: PpuState) (_: PpuBus) (from: int) (color: uint32) : unit =
        let baseIdx = state.Scanline * 256

        for px in from..255 do
            state.FrameBuffer.[baseIdx + px] <- color

    let internal clearRow (state: PpuState) : unit =
        for px in 0..255 do
            state.BgLine.[px] <- 0uy

    let internal keepRow (state: PpuState) (_: PpuBus) (_: int) (fineX: int) : unit =
        let srcColorBit = state.BgSrcColorBit

        for px in 0..255 do
            FastArray.setUnchecked px (FastArray.itemUnchecked (px + fineX) srcColorBit) state.BgLine

    let internal drawLine (state: PpuState) (_: PpuBus) (_: int) (fineX: int) : unit =
        let baseIdx = state.Scanline * 256
        let palBuf = state.BgPalBuf
        let bgColor = palBuf.[0]
        let srcColorBit = state.BgSrcColorBit
        let srcPal = state.BgSrcPal

        for px in 0..255 do
            let s = px + fineX
            let colorBit = int (FastArray.itemUnchecked s srcColorBit)

            state.BgLine.[px] <- byte colorBit

            let argb =
                if colorBit = 0 then
                    bgColor
                else
                    let pal = int (FastArray.itemUnchecked s srcPal)
                    FastArray.itemUnchecked (pal * 4 + colorBit) palBuf

            if px < 8 && state.Mask &&& PpuState.MaskBgLeftClip = 0uy then
                state.FrameBuffer.[baseIdx + px] <- bgColor
            else
                state.FrameBuffer.[baseIdx + px] <- argb
#endif
