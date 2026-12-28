module FsNes.Core.Tests.Unit.Mapper.SerialEepromTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// mapper 16 submapper 5 の 24C02 と、mapper 159 の X24C01。24C02 の出典: ST M24C02 のデータシート DS9398
// X24C01 の出典: https://www.nesdev.org/wiki/INES_Mapper_159
// X24C01 のページが 4 バイトである出典: https://www.nesdev.org/wiki/Talk:INES_Mapper_159

let private start (e: SerialEeprom) =
    e.Write(0, 1)
    e.Write(1, 1)
    e.Write(1, 0)
    e.Write(0, 0)

let private stop (e: SerialEeprom) =
    e.Write(0, 0)
    e.Write(1, 0)
    e.Write(1, 1)

let private sendBit (e: SerialEeprom) (b: int) =
    e.Write(0, b)
    e.Write(1, b)
    e.Write(0, b)

let private sendByte (e: SerialEeprom) (v: int) : int =
    for i in 7..-1..0 do
        sendBit e ((v >>> i) &&& 1)

    e.Write(0, 1)
    e.Write(1, 1)
    let ack = e.Read()
    e.Write(0, 1)
    ack

let private readByte (e: SerialEeprom) (masterAck: bool) : int =
    let mutable v = 0

    for _ in 1..8 do
        e.Write(0, 1)
        e.Write(1, 1)
        v <- (v <<< 1) ||| e.Read()
        e.Write(0, 1)

    sendBit e (if masterAck then 0 else 1)
    v

let private write24C02 (e: SerialEeprom) (addr: int) (data: int list) =
    start e
    sendByte e 0xA0 |> should equal 0
    sendByte e addr |> should equal 0

    for d in data do
        sendByte e d |> should equal 0

    stop e

let private read24C02 (e: SerialEeprom) (addr: int) (count: int) : int list =
    start e
    sendByte e 0xA0 |> should equal 0
    sendByte e addr |> should equal 0
    start e
    sendByte e 0xA1 |> should equal 0
    let bytes = [ for i in 1..count -> readByte e (i < count) ]
    stop e
    bytes

let private bitReverse7 (v: int) =
    Seq.fold (fun acc i -> (acc <<< 1) ||| ((v >>> i) &&& 1)) 0 [ 0..6 ]

[<Fact>]
let ``24C02: 1 バイト書いて、同じアドレスを読むと同じ値`` () =
    let e = SerialEeprom(C24C02)
    write24C02 e 0x42 [ 0x5A ]
    read24C02 e 0x42 1 |> should equal [ 0x5A ]

[<Fact>]
let ``24C02: 停止を送らずに開始し直すと、書いた値は確定しない`` () =
    let e = SerialEeprom(C24C02)
    start e
    sendByte e 0xA0 |> ignore
    sendByte e 0x10 |> ignore
    sendByte e 0x77 |> ignore
    read24C02 e 0x10 1 |> should equal [ 0xFF ]

[<Fact>]
let ``24C02: 開始し直す前に送った値は、あとの書き込みの停止でも書かれない`` () =
    let e = SerialEeprom(C24C02)
    start e
    sendByte e 0xA0 |> ignore
    sendByte e 0x10 |> ignore
    sendByte e 0x77 |> ignore
    write24C02 e 0x20 [ 0x01 ]
    read24C02 e 0x10 1 |> should equal [ 0xFF ]
    read24C02 e 0x20 1 |> should equal [ 0x01 ]

[<Fact>]
let ``24C02: ページ書き込みは 16 バイトのページの中で回り込む`` () =
    let e = SerialEeprom(C24C02)
    write24C02 e 0x1E [ 1; 2; 3; 4 ]
    read24C02 e 0x1E 2 |> should equal [ 1; 2 ]
    read24C02 e 0x10 2 |> should equal [ 3; 4 ]
    read24C02 e 0x20 1 |> should equal [ 0xFF ]

[<Fact>]
let ``24C02: 続けて読むとアドレスが進み、0xFF の次は 0x00`` () =
    let e = SerialEeprom(C24C02)
    write24C02 e 0xF0 [ 0xAA ]
    write24C02 e 0x00 [ 0xBB ]
    write24C02 e 0xFF [ 0xCC ]
    read24C02 e 0xFF 2 |> should equal [ 0xCC; 0xBB ]

[<Fact>]
let ``24C02: 制御バイトだけの読み出しは、書いた最後のバイトの次から読む`` () =
    let e = SerialEeprom(C24C02)
    write24C02 e 0x30 [ 0x11; 0x22 ]
    write24C02 e 0x32 [ 0x33 ]
    write24C02 e 0x30 [ 0x11; 0x22 ]
    start e
    sendByte e 0xA1 |> should equal 0
    readByte e false |> should equal 0x33
    stop e

[<Fact>]
let ``24C02: 上の 4 bit が 1010 でない制御バイトには ACK を返さない`` () =
    let e = SerialEeprom(C24C02)
    start e
    sendByte e 0xB0 |> should equal 1

[<Fact>]
let ``24C02: 読み出しで ACK を返さなければ、それ以上 SDA を下げない`` () =
    let e = SerialEeprom(C24C02)
    write24C02 e 0x00 [ 0x00; 0x00 ]
    start e
    sendByte e 0xA0 |> ignore
    sendByte e 0x00 |> ignore
    start e
    sendByte e 0xA1 |> ignore
    readByte e false |> should equal 0x00
    readByte e false |> should equal 0xFF

[<Fact>]
let ``X24C01: 開始のあとにアドレス 7 bit と読み書きの bit を上の桁から送る`` () =
    let e = SerialEeprom(X24C01)
    start e
    sendByte e ((0x25 <<< 1) ||| 0) |> should equal 0
    sendByte e 0x9C |> should equal 0
    stop e
    e.SnapshotMemory().[0x25] |> should equal 0x9Cuy
    start e
    sendByte e ((0x25 <<< 1) ||| 1) |> should equal 0
    readByte e false |> should equal 0x9C
    stop e

[<Fact>]
let ``X24C01: 下の桁から送るゲームの読み書きは、ビットを裏返した番地と値で往復する`` () =
    let e = SerialEeprom(X24C01)

    let lsbFirst v =
        bitReverse7 (v >>> 1) <<< 1 ||| (v &&& 1)

    let reverse8 v =
        Seq.fold (fun acc i -> (acc <<< 1) ||| ((v >>> i) &&& 1)) 0 [ 0..7 ]

    start e
    sendByte e (lsbFirst ((0x03 <<< 1) ||| 0)) |> ignore
    sendByte e (reverse8 0x01) |> ignore
    stop e
    e.SnapshotMemory().[bitReverse7 0x03] |> should equal (byte (reverse8 0x01))
    start e
    sendByte e (lsbFirst ((0x03 <<< 1) ||| 1)) |> ignore
    reverse8 (readByte e false) |> should equal 0x01
    stop e

[<Fact>]
let ``X24C01: ページ書き込みは 4 バイトのページの中で回り込む`` () =
    let e = SerialEeprom(X24C01)
    start e
    sendByte e (0x06 <<< 1) |> ignore

    for d in [ 1; 2; 3 ] do
        sendByte e d |> ignore

    stop e
    let m = e.SnapshotMemory()
    [ m.[6]; m.[7]; m.[4]; m.[8] ] |> should equal [ 1uy; 2uy; 3uy; 0xFFuy ]

[<Fact>]
let ``X24C01: 続けて読むとアドレスが進み、0x7F の次は 0x00`` () =
    let e = SerialEeprom(X24C01)
    let m = Array.init 128 byte
    e.LoadMemory m
    start e
    sendByte e ((0x7F <<< 1) ||| 1) |> ignore
    let a = readByte e true
    let b = readByte e false
    stop e
    [ a; b ] |> should equal [ 0x7F; 0x00 ]

[<Fact>]
let ``大きさは X24C01 が 128 バイト、24C02 が 256 バイトで、初めは 0xFF`` () =
    SerialEeprom(X24C01).SnapshotMemory() |> should equal (Array.create 128 0xFFuy)
    SerialEeprom(C24C02).SnapshotMemory() |> should equal (Array.create 256 0xFFuy)

[<Fact>]
let ``途中の状態を FullSnapshot から Restore すると、続きが同じに進む`` () =
    let a = SerialEeprom(C24C02)
    write24C02 a 0x08 [ 0x12; 0x34 ]
    start a
    sendByte a 0xA0 |> ignore
    sendByte a 0x08 |> ignore
    sendByte a 0x56 |> ignore
    let b = SerialEeprom(C24C02)
    b.Restore(a.FullSnapshot())
    b.FullSnapshot() |> should equal (a.FullSnapshot())
    stop a
    stop b
    read24C02 b 0x08 2 |> should equal (read24C02 a 0x08 2)
    read24C02 b 0x08 1 |> should equal [ 0x56 ]
