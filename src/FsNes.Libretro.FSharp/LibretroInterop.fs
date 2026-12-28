namespace FsNes.Libretro.FSharp

open System.Runtime.InteropServices

module RetroConst =
    [<Literal>]
    let ApiVersion = 1u

    [<Literal>]
    let DeviceJoypad = 1u

    [<Literal>]
    let IdJoypadB = 0u

    [<Literal>]
    let IdJoypadSelect = 2u

    [<Literal>]
    let IdJoypadStart = 3u

    [<Literal>]
    let IdJoypadUp = 4u

    [<Literal>]
    let IdJoypadDown = 5u

    [<Literal>]
    let IdJoypadLeft = 6u

    [<Literal>]
    let IdJoypadRight = 7u

    [<Literal>]
    let IdJoypadA = 8u

    [<Literal>]
    let EnvSetPixelFormat = 10u

    [<Literal>]
    let EnvSetInputDescriptors = 11u

    [<Literal>]
    let PixelFormatXrgb8888 = 1

    [<Literal>]
    let RegionNtsc = 0u

    [<Literal>]
    let MemorySaveRam = 0u

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroSystemInfo =
    val mutable library_name: nativeint
    val mutable library_version: nativeint
    val mutable valid_extensions: nativeint
    val mutable need_fullpath: byte
    val mutable block_extract: byte

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroGameGeometry =
    val mutable base_width: uint32
    val mutable base_height: uint32
    val mutable max_width: uint32
    val mutable max_height: uint32
    val mutable aspect_ratio: float32

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroSystemTiming =
    val mutable fps: float
    val mutable sample_rate: float

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroSystemAvInfo =
    val mutable geometry: RetroGameGeometry
    val mutable timing: RetroSystemTiming

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroGameInfo =
    val mutable path: nativeint
    val mutable data: nativeint
    val mutable size: unativeint
    val mutable meta: nativeint

[<Struct; StructLayout(LayoutKind.Sequential)>]
type RetroInputDescriptor =
    val mutable port: uint32
    val mutable device: uint32
    val mutable index: uint32
    val mutable id: uint32
    val mutable description: nativeint

[<UnmanagedFunctionPointer(CallingConvention.Cdecl)>]
type RetroEnvironmentFn = delegate of cmd: uint32 * data: nativeint -> byte

[<UnmanagedFunctionPointer(CallingConvention.Cdecl)>]
type RetroVideoRefreshFn = delegate of data: nativeint * width: uint32 * height: uint32 * pitch: unativeint -> unit

[<UnmanagedFunctionPointer(CallingConvention.Cdecl)>]
type RetroAudioSampleBatchFn = delegate of data: nativeint * frames: unativeint -> unativeint

[<UnmanagedFunctionPointer(CallingConvention.Cdecl)>]
type RetroInputPollFn = delegate of unit -> unit

[<UnmanagedFunctionPointer(CallingConvention.Cdecl)>]
type RetroInputStateFn = delegate of port: uint32 * device: uint32 * index: uint32 * id: uint32 -> int16
