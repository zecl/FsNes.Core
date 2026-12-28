module FsNes.Core.Tests.Unit.Mapper.Mapper155Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Mapper

// $8000 と $E000 の 128 通りを書き、$8000 と $C000 の窓に出たバンクと、WRAM の読み書きを記録するプログラム。
// 出典: https://github.com/pinobatch/little-things-nes/tree/master/mmc1a 、https://www.nesdev.org/wiki/MMC1

[<Literal>]
let private Banks = 16

[<Literal>]
let private BankNumber = 0x3FD0

let private program: byte[] =
    let register (address: int) = // STA address / LSR A を 5 回
        Array.concat (Array.replicate 5 [| 0x8Duy; byte address; byte (address >>> 8); 0x4Auy |])

    let start = [| 0x78uy; 0xD8uy; 0xA0uy; 0uy |] // SEI / CLD / LDY #0

    let body =
        Array.concat
            [ [| 0xA9uy; 0x80uy; 0x8Duy; 0x00uy; 0x80uy |] // LDA #$80 / STA $8000
              [| 0x98uy; 0x4Auy; 0x4Auy; 0x4Auy; 0x29uy; 0x0Cuy |] // TYA / LSR x3 / AND #$0C
              register 0x8000
              [| 0x98uy |] // TYA
              register 0xE000
              [| 0xADuy; 0xD0uy; 0xBFuy; 0x99uy; 0x00uy; 0x03uy |] // LDA $BFD0 / STA $0300,Y
              [| 0xADuy; 0xD0uy; 0xFFuy; 0x99uy; 0x80uy; 0x03uy |] // LDA $FFD0 / STA $0380,Y
              [| 0x8Cuy; 0x00uy; 0x60uy |] // STY $6000
              [| 0xADuy; 0x00uy; 0x60uy; 0x99uy; 0x00uy; 0x04uy |] // LDA $6000 / STA $0400,Y
              [| 0xC8uy |] ] // INY

    let loop = 0xC000 + start.Length
    let finish = loop + body.Length + 5

    Array.concat
        [ start
          body
          [| 0x30uy; 0x03uy; 0x4Cuy; byte loop; byte (loop >>> 8) |] // BMI +3 / JMP loop
          [| 0x8Cuy; 0x00uy; 0x05uy |] // STY $0500
          [| 0x4Cuy; byte (finish + 3); byte (finish >>> 8) |] ] // JMP *

let private rom (mapper: int) : byte[] =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; byte Banks; 0uy |] 0 header 0 6
    header.[6] <- byte ((mapper &&& 0x0F) <<< 4)
    header.[7] <- byte (mapper &&& 0xF0)

    let bank (number: int) =
        let data = Array.zeroCreate<byte> 0x4000
        Array.blit program 0 data 0 program.Length
        data.[BankNumber] <- byte number
        Array.blit [| 0x00uy; 0xC0uy; 0x00uy; 0xC0uy; 0x00uy; 0xC0uy |] 0 data 0x3FFA 6
        data

    Array.concat (header :: List.init Banks bank)

/// プログラムを最後まで走らせ、$0300 からの 3 つの表を返す
let private run (mapper: int) : byte[] * byte[] * byte[] =
    match NesEmulator.LoadRomBytes(rom mapper) with
    | Error e -> failwith $"{e}"
    | Ok emu ->
        for _ in 1..6 do
            (emu :> IEmulator).RunFrame()

        let read (address: int) =
            NesMachine.peek emu.Machine (uint16 address)

        read 0x0500 |> should equal 0x80uy

        let table (first: int) =
            Array.init 128 (fun i -> read (first + i))

        table 0x0300, table 0x0380, table 0x0400

/// 1 行が 8 通り。1 桁目が $8000 の窓のバンク、2 桁目が $C000 の窓のバンク
let private show (low: byte[]) (high: byte[]) : string list =
    Array.map2 (fun (l: byte) (h: byte) -> $"%x{l}%x{h}") low high
    |> Array.chunkBySize 8
    |> Array.map (String.concat " ")
    |> List.ofArray

/// 32 KB の切り替えは、固定の窓が無く、バンクの番号の一番下の bit を使わない
let private switch32K =
    [ "01 01 23 23 45 45 67 67"
      "89 89 ab ab cd cd ef ef"
      "01 01 23 23 45 45 67 67"
      "89 89 ab ab cd cd ef ef" ]

[<Fact>]
let ``MMC1A は $E000 の bit4 が 1 のとき、固定の窓でも bit3 で PRG の上半分を選ぶ`` () =
    let low, high, _ = run 155

    show low high
    |> should
        equal
        (switch32K
         @ switch32K
         @ [ "00 01 02 03 04 05 06 07"
             "08 09 0a 0b 0c 0d 0e 0f"
             "00 01 02 03 04 05 06 07"
             "88 89 8a 8b 8c 8d 8e 8f"
             "0f 1f 2f 3f 4f 5f 6f 7f"
             "8f 9f af bf cf df ef ff"
             "07 17 27 37 47 57 67 77"
             "8f 9f af bf cf df ef ff" ])

[<Fact>]
let ``MMC1B は $E000 の bit4 で PRG のバンクが変わらない`` () =
    let low, high, _ = run 1

    show low high
    |> should
        equal
        (switch32K
         @ switch32K
         @ [ "00 01 02 03 04 05 06 07"
             "08 09 0a 0b 0c 0d 0e 0f"
             "00 01 02 03 04 05 06 07"
             "08 09 0a 0b 0c 0d 0e 0f"
             "0f 1f 2f 3f 4f 5f 6f 7f"
             "8f 9f af bf cf df ef ff"
             "0f 1f 2f 3f 4f 5f 6f 7f"
             "8f 9f af bf cf df ef ff" ])

[<Fact>]
let ``WRAM は MMC1A では切れず、MMC1B では $E000 の bit4 で切れる`` () =
    let readable (mapper: int) =
        let _, _, wram = run mapper
        wram |> Array.mapi (fun i value -> value = byte i)

    readable 155 |> should equal (Array.create 128 true)

    readable 1 |> should equal (Array.init 128 (fun i -> i &&& 0x10 = 0))

[<Fact>]
let ``セーブステートから戻しても MMC1A のまま`` () =
    let load () =
        match NesMachine.loadRomBytes (rom 155) with
        | Ok m -> m
        | Error e -> failwith $"{e}"

    let register (m: NesMachine) (address: uint16) (value: int) =
        for bit in 0..4 do
            NesMachine.write m address (byte ((value >>> bit) &&& 1))

    let saved = load ()
    register saved 0x8000us 0x0C
    register saved 0xE000us 0x12

    match SaveState.applyChecked (load ()) (SaveState.toDto saved) with
    | Error e -> failwith e
    | Ok restored ->
        match NesMachine.mapper restored with
        | Mmc1a s -> s.PrgBank |> should equal 0x12uy
        | other -> failwith $"{other}"

        NesMachine.read restored 0xBFD0us |> should equal 2uy
        NesMachine.read restored 0xFFD0us |> should equal 7uy

[<Fact>]
let ``続けて 2 サイクル書いたとき、MMC1A も 2 回目を無視する`` () =
    match Mapper.markRmwDummyWrite (Mmc1a Mapper1.initial) with
    | ValueSome(Mmc1a s) ->
        s.IgnoreNextWrite |> should equal true
        Mapper1.write s 0x8000us 1uy |> should equal Mapper1.initial
    | other -> failwith $"{other}"
