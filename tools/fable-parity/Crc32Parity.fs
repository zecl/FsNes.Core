/// Fable で JS にした crc32 が .NET と同じ値を出すか確かめる。1 つでも違えば exit 1。
/// 使い方: node tools/fable-parity/build/Crc32Parity.js
/// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build
module FsNes.Tools.Crc32Parity

open System.Text
open FsNes.Core.Cartridge
open FsNes.Tools.NodeJs

// 右の値は .NET の答え（HeaderOverrideTests.fs と同じ）。0..255 は上のビットが立つ値と長めの入力を見る
let private cases =
    [ "123456789", Encoding.UTF8.GetBytes "123456789", "CBF43926"
      "empty", [||], "00000000"
      "[0x00]", [| 0uy |], "D202EF8D"
      "0..255", Array.init 256 byte, "29058C73" ]

let private check (name: string, input: byte[], expected: string) : bool =
    let got = hex (HeaderOverride.crc32 input) 8
    let ok = (got = expected)
    let mark = if ok then "OK " else "NG "
    printfn $"{mark} crc32({name}) JS=0x{got} .NET期待=0x{expected}"
    ok

let private main () =
    if cases |> List.map check |> List.forall id then
        printfn "=> ALL MATCH (.NET==JS 実測一致)"
    else
        printfn "=> MISMATCH"
        exit 1

main ()
