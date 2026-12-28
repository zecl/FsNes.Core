namespace FsNes.Core

type IEmulator =
    abstract RunFrame: unit -> unit
    abstract FrameBuffer: uint32[]
    abstract SetInput: player: int * buttons: byte -> unit
    abstract DrainAudio: unit -> int16[]
    abstract AudioSampleRate: int

type ISaveState =
    abstract SaveState: unit -> byte[]
    abstract LoadState: byte[] -> unit

type ISoftReset =
    abstract SoftReset: unit -> unit

type IExpansionInput =
    abstract SetHyperShot: player: int * run: bool * jump: bool -> unit

    abstract SetOekaTablet: x: int * y: int * touch: bool * click: bool -> unit

    abstract SetZapper: x: int * y: int * trigger: bool -> unit

    abstract ZapperAttached: bool with get, set

    abstract SetPaddle: x: int * button: bool -> unit

    abstract PaddleAttached: Input.PaddleKind option with get, set

    abstract SetMicrophone: held: bool -> unit

    abstract SetFamilyKeys: pressed: int[] -> unit

    abstract FamilyKeyboardAttached: bool with get, set

type IAudibleChannels =
    abstract AudibleMask: Apu.AudibleMask with get, set

type IAudioStems =
    abstract StemsEnabled: bool with get, set

    abstract DrainAudioStems: unit -> int16[] * int16[]

type ISystemPaletteOrder =
    abstract RedInLowByte: bool with get, set

type ISystemPalette =
    abstract SystemPalette: uint32[] with get, set

type IBatterySave =
    abstract TrySaveBattery: unit -> byte[] option
    abstract TryLoadBattery: byte[] -> bool

module BatterySave =
    let savPath (romPath: string) : string =
        let dot = romPath.LastIndexOf('.')

        let slash = max (romPath.LastIndexOf('/')) (romPath.LastIndexOf('\\'))

        if dot > slash then
            romPath.Substring(0, dot) + ".sav"
        else
            romPath + ".sav"
