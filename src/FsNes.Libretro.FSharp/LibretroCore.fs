namespace FsNes.Libretro.FSharp

#nowarn "9"
#nowarn "51"
#nowarn "202"

open System.Runtime.CompilerServices
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open FsNes.Core
open FsNes.Core.Emulator

module LibretroCore =
    let mutable private emu: NesEmulator voption = ValueNone
    let private xrgb: uint32[] = Array.zeroCreate (256 * 240)
    let mutable private stereo: int16[] = Array.zeroCreate 2048
    let mutable private serializeSizeValue = 0

    // 電池セーブ（.srm）は自前の pinned バッファを 1 本持ち、その固定アドレスを RetroArch へ渡す。
    // Core の PrgRam を直接 pin すると、ROM を読み直したとき（新しいエミュ）に古い配列を指したままになる。
    let mutable private savBuffer: byte[] voption = ValueNone
    let mutable private savHandle = Unchecked.defaultof<GCHandle>
    let mutable private savSize = 0
    let mutable private batteryInjected = false

    let private freeSaveBuffer () =
        if savHandle.IsAllocated then
            savHandle.Free()

        savBuffer <- ValueNone
        savSize <- 0

    let private allocSaveBuffer (size: int) =
        freeSaveBuffer ()

        if size > 0 then
            let buf = Array.zeroCreate size
            savHandle <- GCHandle.Alloc(buf, GCHandleType.Pinned)
            savBuffer <- ValueSome buf
            savSize <- size

    let mutable private environCb: RetroEnvironmentFn voption = ValueNone
    let mutable private videoCb: RetroVideoRefreshFn voption = ValueNone
    let mutable private audioBatchCb: RetroAudioSampleBatchFn voption = ValueNone
    let mutable private inputPollCb: RetroInputPollFn voption = ValueNone
    let mutable private inputStateCb: RetroInputStateFn voption = ValueNone

    [<Literal>]
    let Name = "FsNes.Core"

    [<Literal>]
    let Version = "1.0.1"

    let private nameStr = Marshal.StringToHGlobalAnsi Name
    let private versionStr = Marshal.StringToHGlobalAnsi Version
    let private extStr = Marshal.StringToHGlobalAnsi "nes"

    // RetroArch の setter で 1 回だけ delegate にする（毎フレーム作らない）。
    let private toDelegate<'T when 'T :> System.Delegate> (ptr: nativeint) : 'T voption =
        if ptr = 0n then
            ValueNone
        else
            ValueSome(Marshal.GetDelegateForFunctionPointer<'T> ptr)

    let private readButton (port: uint32) (id: uint32) : bool =
        match inputStateCb with
        | ValueSome cb -> cb.Invoke(port, RetroConst.DeviceJoypad, 0u, id) <> 0s
        | ValueNone -> false

    [<UnmanagedCallersOnly(EntryPoint = "retro_api_version", CallConvs = [| typeof<CallConvCdecl> |])>]
    let apiVersion () : uint32 = RetroConst.ApiVersion

    [<UnmanagedCallersOnly(EntryPoint = "retro_get_system_info", CallConvs = [| typeof<CallConvCdecl> |])>]
    let getSystemInfo (info: nativeptr<RetroSystemInfo>) : unit =
        try
            let mutable r = RetroSystemInfo()
            r.library_name <- nameStr
            r.library_version <- versionStr
            r.valid_extensions <- extStr
            r.need_fullpath <- 0uy
            r.block_extract <- 0uy
            NativePtr.write info r
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_get_system_av_info", CallConvs = [| typeof<CallConvCdecl> |])>]
    let getSystemAvInfo (info: nativeptr<RetroSystemAvInfo>) : unit =
        try
            let mutable g = RetroGameGeometry()
            g.base_width <- 256u
            g.base_height <- 240u
            g.max_width <- 256u
            g.max_height <- 240u
            g.aspect_ratio <- 0.0f
            let mutable t = RetroSystemTiming()
            t.fps <- 60.0988
            t.sample_rate <- 44100.0
            let mutable r = RetroSystemAvInfo()
            r.geometry <- g
            r.timing <- t
            NativePtr.write info r
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_environment", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setEnvironment (cb: nativeint) : unit =
        try
            environCb <- toDelegate cb
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_video_refresh", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setVideoRefresh (cb: nativeint) : unit =
        try
            videoCb <- toDelegate cb
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_audio_sample", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setAudioSample (_cb: nativeint) : unit = ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_audio_sample_batch", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setAudioSampleBatch (cb: nativeint) : unit =
        try
            audioBatchCb <- toDelegate cb
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_input_poll", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setInputPoll (cb: nativeint) : unit =
        try
            inputPollCb <- toDelegate cb
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_input_state", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setInputState (cb: nativeint) : unit =
        try
            inputStateCb <- toDelegate cb
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_init", CallConvs = [| typeof<CallConvCdecl> |])>]
    let init () : unit = ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_deinit", CallConvs = [| typeof<CallConvCdecl> |])>]
    let deinit () : unit =
        try
            emu <- ValueNone
            freeSaveBuffer ()
            batteryInjected <- false
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_set_controller_port_device", CallConvs = [| typeof<CallConvCdecl> |])>]
    let setControllerPortDevice (_port: uint32) (_device: uint32) : unit = ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_reset", CallConvs = [| typeof<CallConvCdecl> |])>]
    let reset () : unit =
        try
            match emu with
            | ValueSome e -> (e :> ISoftReset).SoftReset()
            | ValueNone -> ()
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_load_game", CallConvs = [| typeof<CallConvCdecl> |])>]
    let loadGame (game: nativeptr<RetroGameInfo>) : byte =
        try
            if NativePtr.isNullPtr game then
                0uy
            else
                let g = NativePtr.read game

                if g.data = 0n || g.size = 0un then
                    0uy
                else
                    // game->data は呼び出し中しか有効でないので、managed へ写して持つ。
                    let rom = Array.zeroCreate<byte> (int g.size)
                    Marshal.Copy(g.data, rom, 0, rom.Length)

                    match NesEmulator.LoadRomBytes rom with
                    | Error _ -> 0uy
                    | Ok e ->
                        emu <- ValueSome e

                        // XRGB8888 の要求は load_game の中で出す（set_environment の時点では効かない）。
                        match environCb with
                        | ValueSome cb ->
                            let mutable fmt = RetroConst.PixelFormatXrgb8888
                            cb.Invoke(RetroConst.EnvSetPixelFormat, NativePtr.toNativeInt &&fmt) |> ignore
                            InputDescriptors.send cb
                        | ValueNone -> ()

                        serializeSizeValue <-
                            SaveStateBridge.fixedSizeFor (SaveStateJson.serialize(e.SaveStateDto()).Length)

                        // 注入は load_game の中でやると、.srm がまだ載っていない空のバッファを入れてしまう。初回 run まで遅らせる。
                        batteryInjected <- false

                        let size =
                            match (e :> IBatterySave).TrySaveBattery() with
                            | Some b -> b.Length
                            | None -> 0

                        allocSaveBuffer size
                        1uy
        with _ ->
            0uy

    [<UnmanagedCallersOnly(EntryPoint = "retro_load_game_special", CallConvs = [| typeof<CallConvCdecl> |])>]
    let loadGameSpecial (_gameType: uint32) (_info: nativeptr<RetroGameInfo>) (_num: unativeint) : byte = 0uy

    [<UnmanagedCallersOnly(EntryPoint = "retro_unload_game", CallConvs = [| typeof<CallConvCdecl> |])>]
    let unloadGame () : unit =
        try
            emu <- ValueNone
            freeSaveBuffer ()
            batteryInjected <- false
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_get_region", CallConvs = [| typeof<CallConvCdecl> |])>]
    let getRegion () : uint32 = RetroConst.RegionNtsc

    [<UnmanagedCallersOnly(EntryPoint = "retro_run", CallConvs = [| typeof<CallConvCdecl> |])>]
    let run () : unit =
        try
            match emu with
            | ValueNone -> ()
            | ValueSome ne ->
                let e = ne :> IEmulator
                let bs = ne :> IBatterySave

                match savBuffer with
                | ValueSome buf when BatterySram.shouldInject batteryInjected true ->
                    bs.TryLoadBattery buf |> ignore
                    batteryInjected <- true
                | _ -> ()

                match inputPollCb with
                | ValueSome cb -> cb.Invoke()
                | ValueNone -> ()

                for port in 0u .. 1u do
                    let buttons =
                        Transforms.packButtons
                            (readButton port RetroConst.IdJoypadA)
                            (readButton port RetroConst.IdJoypadB)
                            (readButton port RetroConst.IdJoypadSelect)
                            (readButton port RetroConst.IdJoypadStart)
                            (readButton port RetroConst.IdJoypadUp)
                            (readButton port RetroConst.IdJoypadDown)
                            (readButton port RetroConst.IdJoypadLeft)
                            (readButton port RetroConst.IdJoypadRight)

                    e.SetInput(int port, buttons)

                e.RunFrame()

                match videoCb with
                | ValueSome cb ->
                    Transforms.argbToXrgb8888 e.FrameBuffer xrgb
                    use p = fixed xrgb
                    cb.Invoke(NativePtr.toNativeInt p, 256u, 240u, unativeint (256 * 4))
                | ValueNone -> ()

                match audioBatchCb with
                | ValueSome cb ->
                    let mono = e.DrainAudio()

                    if mono.Length > 0 then
                        stereo <- Transforms.monoToStereoInto mono stereo
                        use p = fixed stereo
                        cb.Invoke(NativePtr.toNativeInt p, unativeint mono.Length) |> ignore
                | ValueNone -> ()

                // RetroArch の autosave が読むので、毎フレーム最新の SRAM をバッファへ写す。
                match savBuffer with
                | ValueSome buf ->
                    match bs.TrySaveBattery() with
                    | Some cur -> System.Array.Copy(cur, buf, min cur.Length buf.Length)
                    | None -> ()
                | ValueNone -> ()
        with _ ->
            ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_serialize_size", CallConvs = [| typeof<CallConvCdecl> |])>]
    let serializeSize () : unativeint = unativeint serializeSizeValue

    [<UnmanagedCallersOnly(EntryPoint = "retro_serialize", CallConvs = [| typeof<CallConvCdecl> |])>]
    let serialize (data: nativeint) (size: unativeint) : byte =
        try
            match emu with
            | ValueNone -> 0uy
            | ValueSome e ->
                let json = SaveStateJson.serialize (e.SaveStateDto())
                let cap = int size

                if json.Length > cap then
                    0uy
                else
                    Marshal.Copy(SaveStateBridge.padToLength json cap, 0, data, cap)
                    1uy
        with _ ->
            0uy

    [<UnmanagedCallersOnly(EntryPoint = "retro_unserialize", CallConvs = [| typeof<CallConvCdecl> |])>]
    let unserialize (data: nativeint) (size: unativeint) : byte =
        try
            match emu with
            | ValueNone -> 0uy
            | ValueSome _ when size > unativeint SaveState.MaxBytes -> 0uy
            | ValueSome e ->
                let bytes = Array.zeroCreate<byte> (int size)
                Marshal.Copy(data, bytes, 0, bytes.Length)

                // 版や ROM が合わないときは例外になり、外側で 0 を返す。
                if SaveStateBridge.load e bytes then 1uy else 0uy
        with _ ->
            0uy

    [<UnmanagedCallersOnly(EntryPoint = "retro_get_memory_data", CallConvs = [| typeof<CallConvCdecl> |])>]
    let getMemoryData (id: uint32) : nativeint =
        if BatterySram.shouldExposeData id savBuffer.IsSome then
            savHandle.AddrOfPinnedObject()
        else
            0n

    [<UnmanagedCallersOnly(EntryPoint = "retro_get_memory_size", CallConvs = [| typeof<CallConvCdecl> |])>]
    let getMemorySize (id: uint32) : unativeint =
        unativeint (BatterySram.sramSize id savSize)

    [<UnmanagedCallersOnly(EntryPoint = "retro_cheat_reset", CallConvs = [| typeof<CallConvCdecl> |])>]
    let cheatReset () : unit = ()

    [<UnmanagedCallersOnly(EntryPoint = "retro_cheat_set", CallConvs = [| typeof<CallConvCdecl> |])>]
    let cheatSet (_index: uint32) (_enabled: byte) (_code: nativeint) : unit = ()
