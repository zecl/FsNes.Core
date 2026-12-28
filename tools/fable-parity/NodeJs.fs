/// Node の道具と、比べる値の書き出し。
/// ハッシュと 16 進は JS の式のまま置く。Fable の整数に通すと、Core がマスクし忘れた値まで丸まって、照合で見えなくなる。
module FsNes.Tools.NodeJs

open Fable.Core

[<Import("readFileSync", "node:fs")>]
let private readFileSync (path: string) : obj = jsNative

[<Import("writeFileSync", "node:fs")>]
let private writeFileSync (path: string) (data: obj) : unit = jsNative

[<Emit("new Uint8Array($0)")>]
let private toBytes (buffer: obj) : byte[] = jsNative

[<Emit("process.argv.slice(2)")>]
let argv () : string[] = jsNative

[<Emit("process.exit($0)")>]
let exit (code: int) : 'a = jsNative

let readBytes (path: string) : byte[] = toBytes (readFileSync path)

let writeBytes (path: string) (bytes: byte[]) : unit = writeFileSync path bytes

let writeLines (path: string) (lines: ResizeArray<string>) : unit =
    writeFileSync path (String.concat "\n" lines + "\n")

[<Emit("($0 >>> 0).toString(16).toUpperCase().padStart($1, '0')")>]
let hex (value: 'a) (width: int) : string = jsNative

[<Emit("2166136261")>]
let fnvOffset: uint32 = jsNative

/// trace-frames-native.fsx・savestate-native.fsx と同じ FNV-1a 32bit 変種
[<Emit("(Math.imul($0 ^ ($1 >>> 0), 16777619) >>> 0)")>]
let fnvMix (hash: uint32) (value: 'a) : uint32 = jsNative

[<Emit("($0 & 0xffff)")>]
let low16 (value: 'a) : int = jsNative
