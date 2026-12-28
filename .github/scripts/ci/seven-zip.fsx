// 7z の中の .nes を、フォルダを外して取り出す。読めるのは、LZMA か LZMA2 だけで固めた書庫。ほかの形なら落ちる
module SevenZipReader

#load "lzma.fsx"

open System
open System.Buffers.Binary
open System.IO
open System.Text

let private need (ok: bool) (what: string) =
    if not ok then
        failwith $"7z: {what}"

let private table =
    Array.init 256 (fun i ->
        let mutable c = uint32 i

        for _ in 1..8 do
            c <- if c &&& 1u = 1u then 0xEDB88320u ^^^ (c >>> 1) else c >>> 1

        c)

let crc32 (data: byte[]) =
    let mutable c = UInt32.MaxValue

    for b in data do
        c <- table[int (byte c ^^^ b)] ^^^ (c >>> 8)

    ~~~c

type private Reader(data: byte[]) =
    let mutable at = 0

    member _.Take(count: int) =
        need (count >= 0 && count <= data.Length - at) "途中で切れている"
        at <- at + count
        data[at - count .. at - 1]

    member r.Byte() = r.Take 1 |> Array.head |> int

    member r.UInt32() =
        BinaryPrimitives.ReadUInt32LittleEndian(r.Take 4)

    /// 先頭のバイトの上から続く 1 の数だけ、後ろにバイトが続く可変長の数
    member r.Number() : int64 =
        let first = r.Byte()

        let rec go i mask value =
            if i = 8 then
                value
            elif first &&& mask = 0 then
                value ||| (uint64 (first &&& (mask - 1)) <<< (8 * i))
            else
                go (i + 1) (mask >>> 1) (value ||| (uint64 (r.Byte()) <<< (8 * i)))

        let value = go 0 0x80 0UL
        need (value <= uint64 Int64.MaxValue) "数が大きすぎる"
        int64 value

    member r.Count() =
        let n = r.Number()
        need (n <= 0xFFFFFFL) "数が大きすぎる"
        int n

    member r.Numbers(count: int) = [ for _ in 1..count -> r.Number() ]

    member r.Bits(count: int) =
        let raw = r.Take((count + 7) / 8)
        [ for i in 0 .. count - 1 -> raw[i / 8] &&& (0x80uy >>> (i % 8)) <> 0uy ]

    member r.Digests(count: int) =
        let known =
            if r.Byte() <> 0 then
                List.replicate count true
            else
                r.Bits count

        [ for k in known -> if k then Some(r.UInt32()) else None ]

    /// 0x00 が来るまで、欄の番号を渡す
    member r.Fields(field: int -> unit) =
        let mutable kind = r.Byte()

        while kind <> 0 do
            field kind
            kind <- r.Byte()

let private unknown (kind: int) = failwith $"7z: 知らない欄 0x%02x{kind}"

type private Streams =
    { Base: int64
      Packed: int64 list
      Methods: (int64 -> byte[] -> byte[]) list
      Sizes: int64 list
      Parts: (int64 * uint32 option) list list }

let private folder (r: Reader) =
    need (r.Number() = 1L) "1 つの方式で固めた書庫だけ読める"
    let flag = r.Byte()
    need (flag &&& 0xF0 = 0x20) "方式の形が違う"
    let id = Convert.ToHexString(r.Take(flag &&& 0x0F))
    let props = r.Take(r.Count())

    match id with
    | "030101" ->
        need (props.Length = 5) "LZMA の設定の長さが違う"
        Lzma.lzma1 (int props[0]) (BinaryPrimitives.ReadUInt32LittleEndian(props[1..]))
    | "21" ->
        need (props.Length = 1 && props[0] <= 40uy) "LZMA2 の設定が違う"
        let p = int props[0]

        Lzma.lzma2 (
            if p = 40 then
                UInt32.MaxValue
            else
                uint32 (2 ||| (p &&& 1)) <<< (p / 2 + 11)
        )
    | _ -> failwith $"7z: 知らない方式 {id}"

let private substreams (r: Reader) (sizes: int64 list) (crcs: uint32 option list) =
    let mutable kind = r.Byte()

    let counts =
        if kind = 0x0D then
            let counts = [ for _ in sizes -> r.Count() ]
            kind <- r.Byte()
            counts
        else
            [ for _ in sizes -> 1 ]

    let each =
        [ for total, count in List.zip sizes counts do
              if count = 0 then
                  []
              else
                  let own = if kind = 0x09 then r.Numbers(count - 1) else []
                  need (count = own.Length + 1) "ファイルごとの大きさが無い"
                  let last = List.fold (fun left n -> if n > left then -1L else left - n) total own
                  need (last >= 0L) "ファイルごとの大きさが合わない"
                  own @ [ last ] ]

    if kind = 0x09 then
        kind <- r.Byte()

    let alone (own: int64 list) (crc: uint32 option) = own.Length = 1 && crc.IsSome

    let missing =
        List.zip each crcs
        |> List.sumBy (fun (own, crc) -> if alone own crc then 0 else own.Length)

    let mutable found = List.replicate missing None

    while kind <> 0 do
        if kind <> 0x0A then
            unknown kind

        found <- r.Digests missing
        kind <- r.Byte()

    [ for own, crc in List.zip each crcs do
          if alone own crc then
              [ (own.Head, crc) ]
          else
              let mine, rest = List.splitAt own.Length found
              found <- rest
              List.zip own mine ]

let private streams (r: Reader) =
    let mutable s =
        { Base = 0L
          Packed = []
          Methods = []
          Sizes = []
          Parts = [] }

    let mutable crcs = []
    let mutable split = false

    r.Fields (function
        | 0x06 ->
            let start = r.Number()
            let count = r.Count()

            s <- { s with Base = start }

            r.Fields (function
                | 0x09 -> s <- { s with Packed = r.Numbers count }
                | 0x0A -> r.Digests count |> ignore
                | kind -> unknown kind)
        | 0x07 ->
            need (r.Byte() = 0x0B) "folder が無い"
            let count = r.Count()
            need (r.Byte() = 0) "外に置いた folder は読めない"
            let methods = [ for _ in 1..count -> folder r ]
            need (r.Byte() = 0x0C) "大きさが無い"

            s <-
                { s with
                    Methods = methods
                    Sizes = r.Numbers count }

            crcs <- List.replicate count None

            r.Fields (function
                | 0x0A -> crcs <- r.Digests count
                | kind -> unknown kind)
        | 0x08 ->
            s <-
                { s with
                    Parts = substreams r s.Sizes crcs }

            split <- true
        | kind -> unknown kind)

    if split then
        s
    else
        { s with
            Parts = [ for n, crc in List.zip s.Sizes crcs -> [ (n, crc) ] ] }

/// data の start から length バイト。はみ出していれば落ちる
let private slice (data: byte[]) (start: int64) (length: int64) =
    need (start >= 0L && length >= 0L && start <= int64 data.Length) "途中で切れている"
    need (length <= int64 data.Length - start) "途中で切れている"
    data.AsSpan(int start, int length).ToArray()

let private unpack (data: byte[]) (s: Streams) =
    need (s.Packed.Length = s.Methods.Length && s.Parts.Length = s.Methods.Length) "詰めた塊の数が合わない"
    need (s.Base <= int64 data.Length) "途中で切れている"
    let mutable at = 32L + s.Base

    [ for (length, size), (expand, own) in List.zip (List.zip s.Packed s.Sizes) (List.zip s.Methods s.Parts) do
          let plain = expand size (slice data at length)
          at <- at + length
          let mutable start = 0L

          for n, crc in own do
              let piece = slice plain start n
              need (crc |> Option.forall ((=) (crc32 piece))) "CRC が合わない"
              start <- start + n
              piece ]

let private namesAndEmpties (r: Reader) =
    let count = r.Count()
    let mutable names = []
    let mutable empty = List.replicate count false

    r.Fields(fun kind ->
        let body = r.Take(r.Count())

        match kind with
        | 0x0E -> empty <- Reader(body).Bits count
        | 0x11 ->
            need (body.Length > 0 && body[0] = 0uy) "外に置いた名前は読めない"
            let all = Encoding.Unicode.GetString(body, 1, body.Length - 1).Split '\000'
            names <- List.ofArray (Array.truncate count all)
        | _ -> ())

    need (names.Length = count) "名前の数が合わない"
    List.zip names empty

/// 書庫の中の（名前、中身）。空のファイルとフォルダは飛ばす
let entries (data: byte[]) : (string * byte[]) list =
    need (data.Length >= 32 && Convert.ToHexString(data, 0, 7) = "377ABCAF271C00") "7z ではない"
    let start = Reader data[8..31]
    need (start.UInt32() = crc32 data[12..31]) "頭の CRC が合わない"
    let offset = BinaryPrimitives.ReadInt64LittleEndian(start.Take 8)
    let size = BinaryPrimitives.ReadInt64LittleEndian(start.Take 8)
    need (offset >= 0L && offset <= int64 data.Length) "途中で切れている"
    let head = slice data (32L + offset) size
    need (start.UInt32() = crc32 head) "見出しの CRC が合わない"
    let mutable r = Reader head
    let mutable kind = r.Byte()

    while kind = 0x17 do
        match unpack data (streams r) with
        | [] -> failwith "7z: 詰めた見出しが空"
        | next :: _ -> r <- Reader next

        kind <- r.Byte()

    need (kind = 0x01) "見出しが無い"
    need (r.Byte() = 0x04) "中身の並びが無い"
    let pieces = unpack data (streams r)
    need (r.Byte() = 0x05) "ファイルの並びが無い"

    let names =
        [ for name, empty in namesAndEmpties r do
              if not empty then
                  name ]

    need (names.Length = pieces.Length) "名前と中身の数が合わない"
    List.zip names pieces

/// フォルダを外した名前で dest に並べる。大文字と小文字だけが違う名前も、重なりと見る
let writeFlat (dest: string) (files: (string * byte[]) list) =
    let names = [ for name, _ in files -> Path.GetFileName(name.Replace('\\', '/')) ]

    match names |> List.countBy _.ToUpperInvariant() |> List.filter (fun (_, n) -> n > 1) with
    | [] -> ()
    | twice -> failwith $"""フォルダを外すと名前が重なる: {String.Join(", ", List.map fst twice)}"""

    Directory.CreateDirectory dest |> ignore

    for name, (_, body) in List.zip names files do
        File.WriteAllBytes(Path.Combine(dest, name), body)

/// 全部読めてから書き出す。戻り値は書いた本数
let extract (archive: string) (dest: string) =
    let roms =
        [ for name, body in entries (File.ReadAllBytes archive) do
              if name.EndsWith(".nes", StringComparison.Ordinal) then
                  name, body ]

    need (not roms.IsEmpty) ".nes が 1 本も無い"
    writeFlat dest roms
    roms.Length
