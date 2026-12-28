/// パッドを読むだけの小さな ROM と、種から作るボタン列。ROM ファイル無しで本体を回す試験が使う
module FsNes.Core.Tests.Support.PadRom

/// NMI のたびに $4016 を 8 bit 読んで $10 に入れ（最初に読む A が bit7 に来る）、$11 に足し込み、$12 を数える。
let private program: (int * byte[] list) list =
    [ 0x00,
      [ [| 0x78uy |] // SEI
        [| 0xD8uy |] // CLD
        [| 0xA2uy; 0xFFuy |] // LDX #$FF
        [| 0x9Auy |] // TXS
        [| 0x2Cuy; 0x02uy; 0x20uy |] // $05: BIT $2002
        [| 0x10uy; 0xFBuy |] // BPL $05
        [| 0x2Cuy; 0x02uy; 0x20uy |] // $0A: BIT $2002
        [| 0x10uy; 0xFBuy |] // BPL $0A
        [| 0xA9uy; 0x80uy |] // LDA #$80
        [| 0x8Duy; 0x00uy; 0x20uy |] // STA $2000（NMI を有効に）
        [| 0x4Cuy; 0x14uy; 0x80uy |] ] // $14: JMP $8014
      0x20,
      [ [| 0xA9uy; 0x01uy |] // LDA #1
        [| 0x8Duy; 0x16uy; 0x40uy |] // STA $4016
        [| 0xA9uy; 0x00uy |] // LDA #0
        [| 0x8Duy; 0x16uy; 0x40uy |] // STA $4016
        [| 0xA2uy; 0x08uy |] // LDX #8
        [| 0xADuy; 0x16uy; 0x40uy |] // $2C: LDA $4016
        [| 0x4Auy |] // LSR A
        [| 0x26uy; 0x10uy |] // ROL $10
        [| 0xCAuy |] // DEX
        [| 0xD0uy; 0xF7uy |] // BNE $2C
        [| 0xA5uy; 0x10uy |] // LDA $10
        [| 0x18uy |] // CLC
        [| 0x65uy; 0x11uy |] // ADC $11
        [| 0x85uy; 0x11uy |] // STA $11
        [| 0xE6uy; 0x12uy |] // INC $12
        [| 0x40uy |] ] // RTI
      0x3FFA, [ [| 0x20uy; 0x80uy |]; [| 0x00uy; 0x80uy |]; [| 0x00uy; 0x80uy |] ] ] // NMI / RESET / IRQ

let rom () : byte[] =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy
    header.[4] <- 1uy // PRG 16KB（$8000 と $C000 の両方に見える）
    header.[5] <- 1uy // CHR 8KB
    let prg = Array.zeroCreate<byte> 16384

    for offset, instrs in program do
        let bytes = Array.concat instrs
        Array.blit bytes 0 prg offset bytes.Length

    Array.concat [ header; prg; Array.zeroCreate 8192 ]

/// 種から作るボタン列（8 コマごとに変える）。
let inputs (seed: uint32) (frames: int) =
    let mutable x = seed

    Array.init frames (fun f ->
        if f % 8 = 0 then
            x <- x * 1664525u + 1013904223u

        byte (x >>> 24))
