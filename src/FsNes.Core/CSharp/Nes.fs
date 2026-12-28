namespace FsNes.CSharp

#if !FABLE_COMPILER
open System
open System.Diagnostics.CodeAnalysis
open System.Runtime.InteropServices
open FsNes.Core
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Input

type RomError =
    | None = 0
    | TooSmall = 1
    | BadMagic = 2
    | UnsupportedMapper = 3
    | UnsupportedFormat = 4
    | EmptyPrgRom = 5
    | ChrRomRequired = 6

[<Flags>]
type Buttons =
    | None = 0
    | A = 0x01
    | B = 0x02
    | Select = 0x04
    | Start = 0x08
    | Up = 0x10
    | Down = 0x20
    | Left = 0x40
    | Right = 0x80

type PaddlePort =
    | None = 0
    | NesPort1 = 1
    | NesPort2 = 2
    | FamicomExpansion = 3

[<Sealed>]
type RomLoadException(error: RomError, message: string) =
    inherit Exception(message)
    member _.Error = error

module internal Convert =
    let romError (e: INes.INesError) =
        match e with
        | INes.FileTooSmall _ -> RomError.TooSmall
        | INes.InvalidMagic -> RomError.BadMagic
        | INes.UnsupportedMapper _ -> RomError.UnsupportedMapper
        | INes.UnsupportedFormat -> RomError.UnsupportedFormat
        | INes.EmptyPrgRom -> RomError.EmptyPrgRom
        | INes.ChrRomRequired _ -> RomError.ChrRomRequired

    let paddleKind (port: PaddlePort) : PaddleKind option =
        match port with
        | PaddlePort.NesPort1 -> Some PaddleKind.NesPort1
        | PaddlePort.NesPort2 -> Some PaddleKind.NesPort2
        | PaddlePort.FamicomExpansion -> Some PaddleKind.FamicomExpansion
        | _ -> Option.None

    let paddlePort (kind: PaddleKind option) : PaddlePort =
        match kind with
        | Some PaddleKind.NesPort1 -> PaddlePort.NesPort1
        | Some PaddleKind.NesPort2 -> PaddlePort.NesPort2
        | Some PaddleKind.FamicomExpansion -> PaddlePort.FamicomExpansion
        | Option.None -> PaddlePort.None

[<Sealed>]
type Nes private (emu: NesEmulator) =
    let e = emu :> IEmulator
    let s = emu :> ISaveState
    let b = emu :> IBatterySave
    let x = emu :> IExpansionInput

    static member FrameWidth = 256

    static member FrameHeight = 240

    static member Load(rom: byte[]) : Nes =
        match NesEmulator.LoadRomBytes rom with
        | Ok emu -> Nes emu
        | Error err -> raise (RomLoadException(Convert.romError err, string err))

    static member TryLoad
        (rom: byte[], [<Out; NotNullWhen(true)>] nes: byref<Nes | null>, [<Out>] error: byref<RomError>)
        : bool =
        match NesEmulator.LoadRomBytes rom with
        | Ok emu ->
            nes <- Nes emu
            error <- RomError.None
            true
        | Error err ->
            nes <- null
            error <- Convert.romError err
            false

    member _.Emulator = emu

    member _.RunFrame() = e.RunFrame()

    member _.Frame: ReadOnlySpan<uint32> = ReadOnlySpan e.FrameBuffer

    member _.SampleRate = e.AudioSampleRate

    member _.DrainAudio() : int16[] = e.DrainAudio()

    member _.SetInput(player: int, buttons: Buttons) = e.SetInput(player, byte buttons)

    member _.Reset() = (emu :> ISoftReset).SoftReset()

    member _.SaveState() : byte[] = s.SaveState()

    member _.LoadState(state: byte[]) = s.LoadState state

    member _.TryLoadState(state: byte[]) : bool =
        match SaveState.deserialize state |> Result.bind emu.TryLoadStateDto with
        | Ok() -> true
        | Error _ -> false

    member _.TryGetBattery([<Out; NotNullWhen(true)>] data: byref<byte[] | null>) : bool =
        match b.TrySaveBattery() with
        | Some bytes ->
            data <- bytes
            true
        | Option.None ->
            data <- null
            false

    member _.LoadBattery(data: byte[]) : bool = b.TryLoadBattery data

    member _.Paddle
        with get () = Convert.paddlePort x.PaddleAttached
        and set (port: PaddlePort) = x.PaddleAttached <- Convert.paddleKind port

    member _.SetPaddle(position: int, button: bool) = x.SetPaddle(position, button)

    member _.ZapperAttached
        with get () = x.ZapperAttached
        and set (on: bool) = x.ZapperAttached <- on

    member _.SetZapper(screenX: int, screenY: int, trigger: bool) = x.SetZapper(screenX, screenY, trigger)
#endif
