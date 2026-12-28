module FsNes.Core.Tests.Unit.Cartridge.SoftPatchTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Cartridge.SoftPatch

let private ascii (s: string) = System.Text.Encoding.ASCII.GetBytes s

let private be3 (n: int) =
    [| byte (n >>> 16); byte (n >>> 8); byte n |]

let private be2 (n: int) = [| byte (n >>> 8); byte n |]

let private ips (records: byte[] list) (tail: byte[]) =
    Array.concat [ yield ascii "PATCH"; yield! records; yield ascii "EOF"; yield tail ]

let private record (offset: int) (data: byte[]) =
    Array.concat [ be3 offset; be2 data.Length; data ]

let private rle (offset: int) (count: int) (value: byte) =
    Array.concat [ be3 offset; be2 0; be2 count; [| value |] ]

let private ok r =
    match r with
    | Ok v -> v
    | Error e -> failwithf "%A" e

let private src = Array.init 16 byte

[<Fact>]
let ``IPS は書き込みと RLE を当て、元より後ろへ書けば伸ばす`` () =
    let p =
        ips [ record 2 [| 0xAAuy; 0xBBuy |]; rle 5 3 0xCCuy; record 17 [| 0xDDuy |] ] [||]

    let out = applyIps src p |> ok
    out.Length |> should equal 18

    out.[0..8]
    |> should equal [| 0uy; 1uy; 0xAAuy; 0xBBuy; 4uy; 0xCCuy; 0xCCuy; 0xCCuy; 8uy |]

    out.[16] |> should equal 0uy
    out.[17] |> should equal 0xDDuy

[<Fact>]
let ``IPS の番地 0x454F46 の書き込みは EOF と見ずに当てる`` () =
    let big = Array.zeroCreate<byte> 0x454F48
    let p = ips [ record 0x454F46 [| 0x11uy |] ] [||]
    let out = applyIps big p |> ok
    out.[0x454F46] |> should equal 0x11uy

[<Fact>]
let ``IPS の EOF のあとの切り詰めは、付いていても付いていなくても読める`` () =
    let p = record 0 [| 0x99uy |]
    (applyIps src (ips [ p ] [||]) |> ok).Length |> should equal 16
    let cut = applyIps src (ips [ p ] (be3 4)) |> ok
    cut |> should equal [| 0x99uy; 1uy; 2uy; 3uy |]

[<Fact>]
let ``IPS が途中で切れていたら断る`` () =
    let whole = ips [ record 0 [| 1uy; 2uy; 3uy |] ] [||]

    applyIps src whole.[0 .. whole.Length - 4]
    |> should equal (Error Truncated: Result<byte[], PatchError>)

    applyIps src (ascii "PATCH")
    |> should equal (Error Truncated: Result<byte[], PatchError>)

    applyIps src (ascii "PATCX")
    |> should equal (Error BadMagic: Result<byte[], PatchError>)

[<Fact>]
let ``IPS の RLE や切り詰めが上限を超えたら、配列を作らずに断る`` () =
    let limit = limitFor src.Length

    match applyIps src (ips [ rle 0xFFFFFF 0xFFFF 1uy ] [||]) with
    | Error(TooLarge n) -> n |> should be (greaterThan limit)
    | other -> failwithf "%A" other

    match applyIps src (ips [] (be3 0xFFFFFF)) with
    | Error(TooLarge _) -> ()
    | other -> failwithf "%A" other

let private varint (n: int64) : byte[] =
    let out = ResizeArray<byte>()
    let mutable d = n
    let mutable go = true

    while go do
        let x = d &&& 0x7FL
        d <- d >>> 7

        if d = 0L then
            out.Add(byte (0x80L ||| x))
            go <- false
        else
            out.Add(byte x)
            d <- d - 1L

    out.ToArray()

let private le4 (c: uint32) =
    [| byte c; byte (c >>> 8); byte (c >>> 16); byte (c >>> 24) |]

let private action (command: int) (length: int) =
    varint (int64 ((length - 1) <<< 2 ||| command))

let private offset (d: int) =
    varint (int64 ((abs d <<< 1) ||| (if d < 0 then 1 else 0)))

/// 元を頭から読み、できあがりの CRC を付けて BPS にする
let private bps (source: byte[]) (target: byte[]) (actions: byte[] list) : byte[] =
    let body =
        Array.concat
            [ yield ascii "BPS1"
              yield varint (int64 source.Length)
              yield varint (int64 target.Length)
              yield varint 0L
              yield! actions
              yield le4 (HeaderOverride.crc32 source)
              yield le4 (HeaderOverride.crc32 target) ]

    Array.append body (le4 (HeaderOverride.crc32 body))

let private target =
    Array.concat
        [ src.[0..3]
          [| 0xE0uy; 0xE1uy; 0xE0uy; 0xE1uy; 0xE0uy; 0xE1uy |]
          src.[8..11] ]

/// SourceRead 4、TargetRead 2、TargetCopy（4 から 4 バイト。書いている所に重なる）、SourceCopy（+8 から 4 バイト）
let private actions =
    [ action 0 4
      Array.append (action 1 2) [| 0xE0uy; 0xE1uy |]
      Array.append (action 3 4) (offset 4)
      Array.append (action 2 4) (offset 8) ]

[<Fact>]
let ``BPS の 4 つの操作で、できあがりのバイト列になる`` () =
    applyBps src (bps src target actions) |> ok |> should equal target

[<Fact>]
let ``BPS の元の CRC が合わなければ当てない`` () =
    let other = Array.copy src
    other.[0] <- 0xFFuy

    applyBps other (bps src target actions)
    |> should equal (Error SourceMismatch: Result<byte[], PatchError>)

[<Fact>]
let ``BPS のできあがりやパッチ自身の CRC が合わなければ断る`` () =
    let wrong = Array.copy target
    wrong.[0] <- 0x55uy

    applyBps src (bps src wrong actions)
    |> should equal (Error TargetMismatch: Result<byte[], PatchError>)

    let p = bps src target actions
    p.[5] <- p.[5] ^^^ 1uy
    applyBps src p |> should equal (Error PatchCorrupt: Result<byte[], PatchError>)

[<Fact>]
let ``BPS のできあがりの大きさが上限を超えたら、配列を作らずに断る`` () =
    let huge =
        let body =
            Array.concat
                [ ascii "BPS1"
                  varint (int64 src.Length)
                  varint (1L <<< 30)
                  varint 0L
                  le4 (HeaderOverride.crc32 src)
                  le4 0u ]

        Array.append body (le4 (HeaderOverride.crc32 body))

    match applyBps src huge with
    | Error(TooLarge _) -> ()
    | other -> failwithf "%A" other

[<Fact>]
let ``BPS が元の外を写そうとしたら断る`` () =
    let t = Array.zeroCreate<byte> 4

    applyBps src (bps src t [ Array.append (action 2 4) (offset 100) ])
    |> should equal (Error OutOfRange: Result<byte[], PatchError>)

/// PRG 16KB・CHR 8KB の iNES
let private nes () =
    Array.concat
        [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
          Array.zeroCreate 10
          Array.zeroCreate (16384 + 8192) ]

[<Fact>]
let ``当てたあと iNES として読めなければ当てない（ヘッダ抜きの番地でずれた IPS）`` () =
    let rom = nes ()
    // 頭のヘッダを壊すパッチ（ヘッダ抜きの番地のつもりで 0 に書いた形）
    applyRom Ips rom (ips [ record 0 [| 0xEAuy; 0xEAuy |] ] [||])
    |> should equal (Error NotINes: Result<byte[], PatchError>)

    let out = applyRom Ips rom (ips [ record 16 [| 0xEAuy |] ] [||]) |> ok
    out.[16] |> should equal 0xEAuy

[<Fact>]
let ``当てたあと PRG が空になる ROM は当てない`` () =
    applyRom Ips (nes ()) (ips [ record 4 [| 0uy |] ] [||])
    |> should equal (Error EmptyPrg: Result<byte[], PatchError>)

[<Fact>]
let ``拡張子で IPS か BPS かを見分ける`` () =
    kindOf "Game.IPS" |> should equal (Some Ips)
    kindOf "game.bps" |> should equal (Some Bps)
    kindOf "game.nes" |> should equal None
