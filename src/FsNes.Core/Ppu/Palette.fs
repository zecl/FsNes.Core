namespace FsNes.Core.Ppu

module Palette =

    let toAbgr (p: uint32) : uint32 =
        0xFF000000u
        ||| ((p &&& 0x0000FFu) <<< 16)
        ||| (p &&& 0x00FF00u)
        ||| ((p >>> 16) &&& 0xFFu)

    let internal indexes: uint32[] = Array.init 64 uint32

    [<Literal>]
    let private DimOnce = 220u

    [<Literal>]
    let private DimTwice = 190u

    let private dim (value: uint32) (others: int) : uint32 =
        match others with
        | 0 -> value
        | 1 -> (value * DimOnce + 128u) >>> 8
        | _ -> (value * DimTwice + 128u) >>> 8

    let tinted (redInLowByte: bool) (colors: uint32[]) : uint32[] =
        Array.init 512 (fun i ->
            let color = colors.[i &&& 0x3F]

            if i &&& 0x0F >= 0x0E then
                color
            else
                let red = (i >>> 6) &&& 1
                let green = (i >>> 7) &&& 1
                let blue = (i >>> 8) &&& 1
                let high, low = if redInLowByte then blue, red else red, blue
                let total = red + green + blue

                (color &&& 0xFF000000u)
                ||| (dim ((color >>> 16) &&& 0xFFu) (total - high) <<< 16)
                ||| (dim ((color >>> 8) &&& 0xFFu) (total - green) <<< 8)
                ||| dim (color &&& 0xFFu) (total - low))

    let nesColors: uint32[] =
        [| 0xFF626262u
           0xFF001C95u
           0xFF1904ACu
           0xFF42009Du
           0xFF61006Bu
           0xFF6E0025u
           0xFF650500u
           0xFF491E00u
           0xFF223700u
           0xFF004900u
           0xFF004F00u
           0xFF004816u
           0xFF00355Eu
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFABABABu
           0xFF0C4EDBu
           0xFF3D2EFFu
           0xFF7115F3u
           0xFF9B0BB9u
           0xFFB01262u
           0xFFA92704u
           0xFF894600u
           0xFF576600u
           0xFF237F00u
           0xFF008900u
           0xFF008332u
           0xFF006D90u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFF57A5FFu
           0xFF8287FFu
           0xFFB46DFFu
           0xFFDF60FFu
           0xFFF863C6u
           0xFFF8746Du
           0xFFDE9020u
           0xFFB3AE00u
           0xFF81C800u
           0xFF56D522u
           0xFF3DD36Fu
           0xFF3EC1C8u
           0xFF4E4E4Eu
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFFBEE0FFu
           0xFFCDD4FFu
           0xFFE0CAFFu
           0xFFF1C4FFu
           0xFFFCC4EFu
           0xFFFDCACEu
           0xFFF5D4AFu
           0xFFE6DF9Cu
           0xFFD3E99Au
           0xFFC2EFA8u
           0xFFB7EFC4u
           0xFFB6EAE5u
           0xFFB8B8B8u
           0xFF000000u
           0xFF000000u |]


    let vivid: uint32[] =
        [| 0xFF626262u
           0xFF002DBCu
           0xFF0C09ECu
           0xFF4700E7u
           0xFF7900ADu
           0xFF94004Eu
           0xFF910000u
           0xFF711A00u
           0xFF3C3E00u
           0xFF005C00u
           0xFF006A00u
           0xFF006500u
           0xFF004F63u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFABABABu
           0xFF0063FFu
           0xFF3531FFu
           0xFF8609FFu
           0xFFCA00FFu
           0xFFEF0090u
           0xFFEB1A00u
           0xFFBE4800u
           0xFF767A00u
           0xFF25A200u
           0xFF00B500u
           0xFF00AF1Bu
           0xFF0091ACu
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFF39B4FFu
           0xFF8580FFu
           0xFFD957FFu
           0xFFFF43FFu
           0xFFFF4AE3u
           0xFFFF694Du
           0xFFFF9900u
           0xFFC8CC00u
           0xFF74F600u
           0xFF2DFF00u
           0xFF07FF6Au
           0xFF0CE4FFu
           0xFF4E4E4Eu
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFFB0E1FFu
           0xFFCECCFFu
           0xFFF0BCFFu
           0xFFFFB4FFu
           0xFFFFB6F4u
           0xFFFFC3B7u
           0xFFFFD685u
           0xFFE9EB69u
           0xFFC7FB6Du
           0xFFABFF8Du
           0xFF9CFFC3u
           0xFF9DF4FFu
           0xFFB8B8B8u
           0xFF000000u
           0xFF000000u |]

    let rgbPpu: uint32[] =
        [| 0xFF6D6D6Du
           0xFF002492u
           0xFF0000DBu
           0xFF6D49DBu
           0xFF92006Du
           0xFFB6006Du
           0xFFB62400u
           0xFF924900u
           0xFF6D4900u
           0xFF244900u
           0xFF006D24u
           0xFF009200u
           0xFF004949u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFB6B6B6u
           0xFF006DDBu
           0xFF0049FFu
           0xFF9200FFu
           0xFFB600FFu
           0xFFFF0092u
           0xFFFF0000u
           0xFFDB6D00u
           0xFF926D00u
           0xFF249200u
           0xFF009200u
           0xFF00B66Du
           0xFF009292u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFF6DB6FFu
           0xFF9292FFu
           0xFFDB6DFFu
           0xFFFF00FFu
           0xFFFF6DFFu
           0xFFFF9200u
           0xFFFFB600u
           0xFFDBDB00u
           0xFF6DDB00u
           0xFF00FF00u
           0xFF49FFDBu
           0xFF00FFFFu
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFFB6DBFFu
           0xFFDBB6FFu
           0xFFFFB6FFu
           0xFFFF92FFu
           0xFFFFB6B6u
           0xFFFFDB92u
           0xFFFFFF49u
           0xFFFFFF6Du
           0xFFB6FF49u
           0xFF92FF6Du
           0xFF49FFDBu
           0xFF92DBFFu
           0xFF000000u
           0xFF000000u
           0xFF000000u |]

    let mono: uint32[] =
        [| 0xFF626262u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF242424u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFABABABu
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF555555u
           0xFF000000u
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFFA6A6A6u
           0xFF4E4E4Eu
           0xFF000000u
           0xFF000000u
           0xFFFFFFFFu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFDBDBDBu
           0xFFB8B8B8u
           0xFF000000u
           0xFF000000u |]

    let gb: uint32[] =
        let lerp (dark: int) (light: int) (g: int) = dark + (light - dark) * g / 255

        mono
        |> Array.map (fun c ->
            let g = int (c &&& 0xFFu)
            let r = lerp 0x0F 0x9B g
            let gg = lerp 0x38 0xBC g
            let b = lerp 0x0F 0x0F g
            0xFF000000u ||| (uint32 r <<< 16) ||| (uint32 gg <<< 8) ||| uint32 b)

    let presets: (string * uint32[])[] =
        [| "DEFAULT", nesColors
           "VIVID", vivid
           "RGB PPU", rgbPpu
           "MONO", mono
           "GB", gb |]
