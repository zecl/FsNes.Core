module FsNes.Core.Tests.Unit.Cpu.DisassemblerTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu

let private mkPeek (program: (uint16 * byte) list) : uint16 -> byte =
    let mem = Array.zeroCreate<byte> 0x10000

    for (a, v) in program do
        mem.[int a] <- v

    fun addr -> mem.[int addr]

[<Fact>]
let ``Immediate を逆アセンブルする`` () =
    let peek = mkPeek [ 0xC000us, 0xA9uy; 0xC001us, 0x01uy ] // LDA #$01
    let line = Disassembler.disassembleOne peek 0xC000us
    line.Text |> should equal "LDA #$01"
    line.Length |> should equal 2
    line.Bytes |> should equal "A9 01"

[<Fact>]
let ``ZeroPage を逆アセンブルする`` () =
    let peek = mkPeek [ 0xC000us, 0x85uy; 0xC001us, 0x00uy ] // STA $00
    let line = Disassembler.disassembleOne peek 0xC000us
    line.Text |> should equal "STA $00"
    line.Length |> should equal 2

[<Fact>]
let ``Absolute を逆アセンブルする`` () =
    let peek = mkPeek [ 0xC000us, 0x4Cuy; 0xC001us, 0x04uy; 0xC002us, 0xC0uy ] // JMP $C004
    let line = Disassembler.disassembleOne peek 0xC000us
    line.Text |> should equal "JMP $C004"
    line.Length |> should equal 3

[<Fact>]
let ``Relative は前方ターゲットを絶対アドレスで表示する`` () =
    let peek = mkPeek [ 0xC006us, 0xF0uy; 0xC007us, 0x02uy ] // BEQ +2 → $C00A
    let line = Disassembler.disassembleOne peek 0xC006us
    line.Text |> should equal "BEQ $C00A"

[<Fact>]
let ``Relative は後方ターゲット（負オフセット）も正しく表示する`` () =
    let peek = mkPeek [ 0xC00Aus, 0xD0uy; 0xC00Bus, 0xFAuy ] // BNE -6 → $C006
    let line = Disassembler.disassembleOne peek 0xC00Aus
    line.Text |> should equal "BNE $C006"

[<Fact>]
let ``Implied は 1 バイトでオペランドなし`` () =
    let peek = mkPeek [ 0xC000us, 0xEAuy ] // NOP
    let line = Disassembler.disassembleOne peek 0xC000us
    line.Text |> should equal "NOP"
    line.Length |> should equal 1

[<Fact>]
let ``未定義オペコードは .byte にフォールバックする`` () =
    let peek = mkPeek [ 0xC000us, 0x02uy ] // $02 は表に無い
    let line = Disassembler.disassembleOne peek 0xC000us
    line.Length |> should equal 1
    line.Text |> should equal ".byte $02"

[<Fact>]
let ``disassembleForward は命令長ぶん進んで列挙する`` () =
    let peek =
        mkPeek
            [ 0xC000us, 0xA9uy
              0xC001us, 0x01uy // LDA #$01
              0xC002us, 0x85uy
              0xC003us, 0x00uy // STA $00
              0xC004us, 0xEAuy ] // NOP

    let lines = Disassembler.disassembleForward peek 0xC000us 3

    lines
    |> List.map (fun l -> l.Address)
    |> should equal [ 0xC000us; 0xC002us; 0xC004us ]

    lines
    |> List.map (fun l -> l.Text)
    |> should equal [ "LDA #$01"; "STA $00"; "NOP" ]
