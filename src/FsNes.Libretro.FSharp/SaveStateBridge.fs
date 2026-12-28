namespace FsNes.Libretro.FSharp

// retro_serialize_size は以前に返した値より大きくできないので、初回の長さの 1.5 倍を固定で申告し、
// 末尾を空白で埋めて固定長にする（STJ は末尾の空白を許す）。
module SaveStateBridge =
    let fixedSizeFor (firstLength: int) : int =
        int (System.Math.Ceiling(float firstLength * 1.5))

    let padToLength (json: byte[]) (length: int) : byte[] =
        if json.Length > length then
            invalidArg (nameof json) $"セーブ長 {json.Length} が固定サイズ {length} を超過しました。"

        let buf = Array.create length 0x20uy
        System.Array.Copy(json, buf, json.Length)
        buf

    let load (e: FsNes.Core.Emulator.NesEmulator) (bytes: byte[]) : bool =
        if bytes.Length > FsNes.Core.Emulator.SaveState.MaxBytes then
            false
        else
            match SaveStateJson.deserialize bytes with
            | None -> false
            | Some dto -> Result.isOk (e.TryLoadStateDto dto)

module BatterySram =
    let sramSize (id: uint32) (savSize: int) : int =
        if id = RetroConst.MemorySaveRam then savSize else 0

    let shouldExposeData (id: uint32) (hasBuffer: bool) : bool =
        id = RetroConst.MemorySaveRam && hasBuffer

    // RetroArch が .srm をバッファへ載せるのは初回 retro_run の前なので、run の先頭で 1 回だけ注入する。
    let shouldInject (injected: bool) (hasBuffer: bool) : bool = not injected && hasBuffer
