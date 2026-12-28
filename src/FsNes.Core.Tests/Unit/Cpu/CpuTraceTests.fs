module FsNes.Core.Tests.Unit.Cpu.CpuTraceTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cpu

// 期待する文字列は nestest.log の実際の行

let private peekOf (pairs: (uint16 * byte) list) : uint16 -> byte =
    let m = Map.ofList pairs
    fun a -> Map.tryFind a m |> Option.defaultValue 0uy

let private base' = CpuState.initial

[<Fact>]
let ``Absolute JMP は注釈を持たない`` () =
    let cpu =
        { base' with
            PC = 0xC000us
            A = 0x00uy
            X = 0x00uy
            Y = 0x00uy
            P = 0x24uy
            SP = 0xFDuy
            Cycles = 7.0 }

    let peek = peekOf [ 0xC000us, 0x4Cuy; 0xC001us, 0xF5uy; 0xC002us, 0xC5uy ]

    CpuTrace.formatLine cpu peek { Scanline = 0; Dot = 21 }
    |> should equal "C000  4C F5 C5  JMP $C5F5                       A:00 X:00 Y:00 P:24 SP:FD PPU:  0, 21 CYC:7"

[<Fact>]
let ``ZeroPage は値の注釈を付加する`` () =
    let cpu =
        { base' with
            PC = 0xC5F7us
            A = 0x00uy
            X = 0x00uy
            Y = 0x00uy
            P = 0x26uy
            SP = 0xFDuy
            Cycles = 12.0 }

    let peek = peekOf [ 0xC5F7us, 0x86uy; 0xC5F8us, 0x00uy; 0x0000us, 0x00uy ]

    CpuTrace.formatLine cpu peek { Scanline = 0; Dot = 36 }
    |> should equal "C5F7  86 00     STX $00 = 00                    A:00 X:00 Y:00 P:26 SP:FD PPU:  0, 36 CYC:12"

[<Fact>]
let ``ZeroPageX は実効アドレスと値を表示する`` () =
    let cpu =
        { base' with
            PC = 0xDBCDus
            A = 0x66uy
            X = 0x00uy
            Y = 0x00uy
            P = 0x67uy
            SP = 0xFBuy
            Cycles = 10393.0 }

    let peek = peekOf [ 0xDBCDus, 0xB4uy; 0xDBCEus, 0x33uy; 0x0033us, 0xAAuy ]

    CpuTrace.formatLine cpu peek { Scanline = 91; Dot = 148 }
    |> should equal "DBCD  B4 33     LDY $33,X @ 33 = AA             A:66 X:00 Y:00 P:67 SP:FB PPU: 91,148 CYC:10393"

[<Fact>]
let ``AbsoluteY は 16-bit 実効アドレスと値を表示する`` () =
    let cpu =
        { base' with
            PC = 0xDF60us
            A = 0x00uy
            X = 0x65uy
            Y = 0x00uy
            P = 0x27uy
            SP = 0xFBuy
            Cycles = 9672.0 }

    let peek =
        peekOf [ 0xDF60us, 0xB9uy; 0xDF61us, 0x00uy; 0xDF62us, 0x03uy; 0x0300us, 0x89uy ]

    CpuTrace.formatLine cpu peek { Scanline = 85; Dot = 31 }
    |> should equal "DF60  B9 00 03  LDA $0300,Y @ 0300 = 89         A:00 X:65 Y:00 P:27 SP:FB PPU: 85, 31 CYC:9672"

[<Fact>]
let ``IndirectX はポインタ・ターゲット・値を表示する`` () =
    let cpu =
        { base' with
            PC = 0xCFDBus
            A = 0x5Duy
            X = 0x00uy
            Y = 0x69uy
            P = 0x27uy
            SP = 0xFBuy
            Cycles = 2547.0 }
    // nn=$80, ee=($80+X=0)=$80, aaaa=peek16zp($80)=$0200, vv=peek($0200)=$5A
    let peek =
        peekOf
            [ 0xCFDBus, 0xA1uy
              0xCFDCus, 0x80uy
              0x0080us, 0x00uy
              0x0081us, 0x02uy
              0x0200us, 0x5Auy ]

    CpuTrace.formatLine cpu peek { Scanline = 22; Dot = 139 }
    |> should equal "CFDB  A1 80     LDA ($80,X) @ 80 = 0200 = 5A    A:5D X:00 Y:69 P:27 SP:FB PPU: 22,139 CYC:2547"

[<Fact>]
let ``IndirectY はベースポインタ・indexed ターゲット・値を表示する`` () =
    let cpu =
        { base' with
            PC = 0xD922us
            A = 0x00uy
            X = 0x65uy
            Y = 0x00uy
            P = 0x27uy
            SP = 0xFBuy
            Cycles = 8760.0 }
    // nn=$89, aaaa=peek16zp($89)=$0300, bbbb=($0300+Y=0)=$0300, vv=peek($0300)=$89
    let peek =
        peekOf
            [ 0xD922us, 0xB1uy
              0xD923us, 0x89uy
              0x0089us, 0x00uy
              0x008Aus, 0x03uy
              0x0300us, 0x89uy ]

    CpuTrace.formatLine cpu peek { Scanline = 77; Dot = 23 }
    |> should equal "D922  B1 89     LDA ($89),Y = 0300 @ 0300 = 89  A:00 X:65 Y:00 P:27 SP:FB PPU: 77, 23 CYC:8760"

[<Fact>]
let ``Indirect JMP は page-wrap バグありで上位バイトを読む`` () =
    let cpu =
        { base' with
            PC = 0xDBB5us
            A = 0x60uy
            X = 0x07uy
            Y = 0x00uy
            P = 0x65uy
            SP = 0xF9uy
            Cycles = 9615.0 }
    // ptr=$02FF: low=peek($02FF)=$00, high=peek($0200)[wrap]=$03 → $0300
    let peek =
        peekOf
            [ 0xDBB5us, 0x6Cuy
              0xDBB6us, 0xFFuy
              0xDBB7us, 0x02uy
              0x02FFus, 0x00uy
              0x0200us, 0x03uy ]

    CpuTrace.formatLine cpu peek { Scanline = 84; Dot = 201 }
    |> should equal "DBB5  6C FF 02  JMP ($02FF) = 0300              A:60 X:07 Y:00 P:65 SP:F9 PPU: 84,201 CYC:9615"

[<Fact>]
let ``Unofficial NOP は star プレフィックスと値の注釈を保持する`` () =
    let cpu =
        { base' with
            PC = 0xC6BDus
            A = 0xAAuy
            X = 0x97uy
            Y = 0x4Euy
            P = 0xEFuy
            SP = 0xF9uy
            Cycles = 14579.0 }

    let peek = peekOf [ 0xC6BDus, 0x04uy; 0xC6BEus, 0xA9uy; 0x00A9us, 0x00uy ]

    CpuTrace.formatLine cpu peek { Scanline = 128; Dot = 89 }
    |> should equal "C6BD  04 A9    *NOP $A9 = 00                    A:AA X:97 Y:4E P:EF SP:F9 PPU:128, 89 CYC:14579"
