namespace FsNes.Core.Cartridge

open FsNes.Core.Ppu

type NsfError =
    | NsfTooShort of length: int
    | NsfBadMagic
    | NsfNoSongs
    | NsfLoadBelow8000 of loadAddress: int

type NsfHeader =
    { Version: int
      SongCount: int
      StartingSong: int
      LoadAddress: int
      InitAddress: int
      PlayAddress: int
      Title: string
      Artist: string
      Copyright: string
      NtscSpeedMicros: int
      InitialBanks: byte[]
      PalNtscFlags: byte
      ExpansionFlags: byte }

module Nsf =

    [<Literal>]
    let HeaderSize = 0x80

    [<Literal>]
    let MapperId = 0x1000

    [<Literal>]
    let DefaultNtscSpeedMicros = 16639

    let private u16 (b: byte[]) (i: int) = int b.[i] ||| (int b.[i + 1] <<< 8)

    let private text (b: byte[]) (offset: int) =
        let mutable n = 0

        while n < 32 && b.[offset + n] <> 0uy do
            n <- n + 1

        System.String(Array.init n (fun i -> char b.[offset + i]))

    let isNsf (data: byte[]) : bool =
        data.Length >= 5
        && data.[0] = 0x4Euy
        && data.[1] = 0x45uy
        && data.[2] = 0x53uy
        && data.[3] = 0x4Duy
        && data.[4] = 0x1Auy

    let parseHeader (data: byte[]) : Result<NsfHeader, NsfError> =
        if data.Length < HeaderSize then
            Error(NsfTooShort data.Length)
        elif not (isNsf data) then
            Error NsfBadMagic
        elif data.[6] = 0uy then
            Error NsfNoSongs
        elif u16 data 8 < 0x8000 then
            Error(NsfLoadBelow8000(u16 data 8))
        else
            let speed = u16 data 0x6E

            Ok
                { Version = int data.[5]
                  SongCount = int data.[6]
                  StartingSong = max 1 (int data.[7])
                  LoadAddress = u16 data 8
                  InitAddress = u16 data 0x0A
                  PlayAddress = u16 data 0x0C
                  Title = text data 0x0E
                  Artist = text data 0x2E
                  Copyright = text data 0x4E
                  NtscSpeedMicros = (if speed = 0 then DefaultNtscSpeedMicros else speed)
                  InitialBanks = Array.sub data 0x70 8
                  PalNtscFlags = data.[0x7A]
                  ExpansionFlags = data.[0x7B] }

    let isBankswitched (h: NsfHeader) : bool =
        h.InitialBanks |> Array.exists (fun b -> b <> 0uy)

    let banksAtReset (h: NsfHeader) : byte[] =
        if isBankswitched h then
            Array.copy h.InitialBanks
        else
            Array.init 8 byte

    let private layoutPrg (h: NsfHeader) (body: byte[]) : byte[] =
        let pad =
            if isBankswitched h then
                h.LoadAddress &&& 0x0FFF
            else
                h.LoadAddress - 0x8000

        let used = pad + body.Length

        let size =
            if isBankswitched h then
                max 0x1000 ((used + 0x0FFF) &&& ~~~0x0FFF)
            else
                0x8000

        let prg = Array.zeroCreate size
        let n = min body.Length (size - pad)
        System.Array.Copy(body, 0, prg, pad, n)
        prg

    let toCartridge (h: NsfHeader) (data: byte[]) : Cartridge =
        let body = Array.sub data HeaderSize (data.Length - HeaderSize)

        { Header =
            { Mapper = MapperId
              PrgBanks = 0
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = layoutPrg h body
          ChrRom = Array.empty
          PrgRam = Array.zeroCreate 0x2000 }
