namespace FsNes.Core.Cartridge

open System
open FsNes.Core.Ppu

module INes =

    [<Literal>]
    let HeaderSize = 16

    let defaultExpansion (data: byte[]) : int option =
        if
            data.Length >= HeaderSize
            && data.[0] = 0x4Euy
            && data.[1] = 0x45uy
            && data.[2] = 0x53uy
            && data.[3] = 0x1Auy
            && (int data.[7] &&& 0x0C) = 0x08
        then
            Some(int data.[15] &&& 0x7F)
        else
            None

    let chrRamSize (data: byte[]) : int option =
        if
            data.Length >= HeaderSize
            && data.[0] = 0x4Euy
            && data.[1] = 0x45uy
            && data.[2] = 0x53uy
            && data.[3] = 0x1Auy
            && (int data.[7] &&& 0x0C) = 0x08
            && data.[11] <> 0uy
        then
            let volatileShift = int data.[11] &&& 0x0F

            let shift =
                if volatileShift <> 0 then
                    volatileShift
                else
                    int data.[11] >>> 4

            Some(64 <<< shift |> max 0x2000 |> min 0x40000)
        else
            None

    [<Literal>]
    let TrainerSize = 512

    type INesError =
        | FileTooSmall of int
        | InvalidMagic
        | UnsupportedMapper of int
        | UnsupportedFormat
        | EmptyPrgRom
        | ChrRomRequired of int

#if FABLE_COMPILER
    let private readHeader (data: byte[]) : Result<CartridgeHeader, INesError> =
#else
    let private readHeader (data: ReadOnlySpan<byte>) : Result<CartridgeHeader, INesError> =
#endif
        if data.Length < HeaderSize then
            Error(FileTooSmall data.Length)
        elif
            data.[0] <> 0x4Euy
            || data.[1] <> 0x45uy
            || data.[2] <> 0x53uy
            || data.[3] <> 0x1Auy
        then
            Error InvalidMagic
        else
            let flags6 = int data.[6]
            let flags7 = int data.[7]

            let isNes2 = flags7 &&& 0x0C = 0x08

            let tailIsClean =
                data.[12] = 0uy && data.[13] = 0uy && data.[14] = 0uy && data.[15] = 0uy

            let isArchaic = not isNes2 && not (flags7 &&& 0x0C = 0x00 && tailIsClean)

            let flags8 = int data.[8]
            let flags9 = int data.[9]

            let isExponentSize = isNes2 && ((flags9 &&& 0x0F) = 0x0F || (flags9 >>> 4) = 0x0F)

            if isExponentSize then
                Error UnsupportedFormat
            else
                let mapperHi = if isArchaic then 0 else flags7 &&& 0xF0
                let mapperEx = if isNes2 then (flags8 &&& 0x0F) <<< 8 else 0
                let mapper = ((flags6 >>> 4) &&& 0x0F) ||| mapperHi ||| mapperEx

                let prgBanks = int data.[4] ||| (if isNes2 then (flags9 &&& 0x0F) <<< 8 else 0)
                let chrBanks = int data.[5] ||| (if isNes2 then (flags9 >>> 4) <<< 8 else 0)

                Ok
                    { Mapper = mapper
                      PrgBanks = prgBanks
                      ChrBanks = chrBanks
                      Mirror = (if flags6 &&& 0x01 = 0 then Horizontal else Vertical)
                      HasBattery = flags6 &&& 0x02 <> 0
                      HasTrainer = flags6 &&& 0x04 <> 0
                      Submapper = (if isNes2 then Some(flags8 >>> 4) else None) }

    let private declaresNoWram (data: byte[]) (header: CartridgeHeader) : bool =
        (int data.[7] &&& 0x0C) = 0x08
        && data.[10] = 0uy
        && not header.HasBattery
        && not header.HasTrainer
        && (match header.Mapper with
            | 0
            | 1
            | 4
            | 10
            | 118
            | 155 -> true
            | _ -> false)

    let private declares32KWram (data: byte[]) (header: CartridgeHeader) : bool =
        let size (shift: int) = if shift = 0 then 0 else 64 <<< shift

        (header.Mapper = 1 || header.Mapper = 155)
        && (int data.[7] &&& 0x0C) = 0x08
        && size (int data.[10] &&& 0x0F) + size (int data.[10] >>> 4) = 0x8000

    let private declaredNes2PrgRam (data: byte[]) : int =
        let size (shift: int) = if shift = 0 then 0 else 64 <<< shift

        if (int data.[7] &&& 0x0C) = 0x08 then
            size (int data.[10] &&& 0x0F) + size (int data.[10] >>> 4)
        else
            0

    let parse (data: byte[]) : Result<Cartridge, INesError> =
#if FABLE_COMPILER
        let span = data
#else
        let span = ReadOnlySpan data
#endif

        match readHeader span with
        | Error e -> Error e
        | Ok header when header.PrgBanks = 0 -> Error EmptyPrgRom
        | Ok header ->
            let prgSize = header.PrgBanks * 16 * 1024
            let chrSize = header.ChrBanks * 8 * 1024
            let prgStart = HeaderSize + (if header.HasTrainer then TrainerSize else 0)
            let chrStart = prgStart + prgSize
            let expected = chrStart + chrSize

            if data.Length < expected then
                Error(FileTooSmall data.Length)
            else
                let prgRom = data.[prgStart .. prgStart + prgSize - 1]

                let chrRom =
                    if chrSize = 0 then
                        [||]
                    else
                        data.[chrStart .. chrStart + chrSize - 1]

                let contentCrc = HeaderOverride.contentCrc32 prgRom chrRom

                let correctedHeader =
                    { header with
                        Mirror = HeaderOverride.resolveMirrorC contentCrc header.Mirror
                        Mapper = HeaderOverride.resolveMapperC contentCrc header.Mapper
                        Submapper =
                            match HeaderOverride.lookupSubmapper contentCrc with
                            | Some s -> Some s
                            | None ->
                                header.Submapper
                                |> Option.orElse (HeaderOverride.lookupInes1Submapper contentCrc) }

                let prgRamSize =
                    if correctedHeader.Mapper = 5 then
                        if (int data.[7] &&& 0x0C) = 0x08 then
                            declaredNes2PrgRam data
                        else
                            64 * 1024
                    elif correctedHeader.Mapper = 0 && header.PrgBanks = 3 then
                        0
                    elif
                        correctedHeader.Mapper = 34
                        && FsNes.Core.Mapper.Mapper34.isBnrom correctedHeader
                    then
                        declaredNes2PrgRam data
                    elif declaresNoWram data correctedHeader then
                        0
                    elif declares32KWram data correctedHeader then
                        32 * 1024
                    else
                        8 * 1024

                let prgRam =
                    if correctedHeader.Mapper = 153 then
                        Array.create prgRamSize 0xFFuy
                    else
                        Array.zeroCreate prgRamSize

                Ok
                    { Header = correctedHeader
                      PrgRom = prgRom
                      ChrRom = chrRom
                      PrgRam = prgRam }

#if !FABLE_COMPILER
    let loadFile (path: string) : Result<Cartridge, INesError> =
        parse (System.IO.File.ReadAllBytes path)
#endif
