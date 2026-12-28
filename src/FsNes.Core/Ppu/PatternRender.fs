namespace FsNes.Core.Ppu

module PatternRender =

    let tilePixels (peek: uint16 -> byte) (tileAddr: uint16) : byte[] =
        let px = Array.zeroCreate 64

        for row in 0..7 do
            let p0 = int (peek (tileAddr + uint16 row))
            let p1 = int (peek (tileAddr + uint16 (row + 8)))

            for col in 0..7 do
                let bit = 7 - col
                let lo = (p0 >>> bit) &&& 1
                let hi = (p1 >>> bit) &&& 1
                px.[row * 8 + col] <- byte (lo ||| (hi <<< 1))

        px

    let renderTable (peek: uint16 -> byte) (baseAddr: uint16) : byte[] =
        let img = Array.zeroCreate (128 * 128)

        for tile in 0..255 do
            let tileX = (tile % 16) * 8
            let tileY = (tile / 16) * 8
            let tilePx = tilePixels peek (baseAddr + uint16 (tile * 16))

            for row in 0..7 do
                for col in 0..7 do
                    img.[(tileY + row) * 128 + (tileX + col)] <- tilePx.[row * 8 + col]

        img
