module FsNes.Core.Tests.Integration.Mapper.Nrom368Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Tests.Support

// NROM-368。PRG 48 KB の頭の 2 KB を捨て、残りを $4800-$FFFF に置く。

let private image (prgBanks: int) =
    Array.concat
        [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; byte prgBanks; 1uy |]
          Array.zeroCreate 10
          // 下の番地だけでも、ページだけでも取り違えが分かる値にする
          Array.init (prgBanks * 0x4000) (fun i -> byte (i ^^^ (i >>> 8) * 37))
          Array.zeroCreate 0x2000 ]

let private busOf (prgBanks: int) =
    match INes.parse (image prgBanks) with
    | Ok cart ->
        Bus.create
            cart
            (Mapper.create cart |> Option.get)
            (PpuState.create ())
            (PpuBus(cart.ChrRom, cart.Header.Mirror)),
        cart
    | Error e -> failwith $"{e}"

[<Fact>]
let ``PRG 48 KB の mapper 0 は $4800-$FFFF に、番地から $4000 を引いた位置を出す`` () =
    let bus, cart = busOf 3

    for address in 0x4800..0xFFFF do
        let want = cart.PrgRom.[address - 0x4000]
        let peeked = Bus.peek bus (uint16 address)
        let read = Bus.read bus (uint16 address) |> snd

        if peeked <> want || read <> want then
            failwith $"${address:X4}: 期待 {want}、Peek {peeked}、読み {read}"

[<Fact>]
let ``PRG 48 KB の mapper 0 は $6000-$7FFF に RAM を持たない`` () =
    let bus, cart = busOf 3
    let before = cart.PrgRom.[0x2000]
    let bus = Bus.write bus 0x6000us (before ^^^ 0xFFuy)
    Bus.read bus 0x6000us |> snd |> should equal before

[<Fact>]
let ``PRG 32 KB の mapper 0 は $4800-$5FFF に何も出さず、$6000-$7FFF は RAM のまま`` () =
    let bus, _ = busOf 2
    Bus.read bus 0x4800us |> snd |> should equal bus.DataBus
    let bus = Bus.write bus 0x6000us 0xA5uy
    Bus.read bus 0x6000us |> snd |> should equal 0xA5uy

let private nametable (rom: string) =
    match NesEmulator.LoadRom(TestRomPaths.romPath "nrom368" rom) with
    | Error e -> failwith $"{rom}: 読み込めない {e}"
    | Ok emu ->
        for _ in 1..60 do
            (emu :> IEmulator).RunFrame()

        let bus = NesMachine.ppuBus emu.Machine
        Array.init 0x3C0 (fun i -> bus.Read(0x2000us + uint16 i))

[<RomFact("nrom368/test1.nes"); Trait("Category", "Rom")>]
let ``nrom368 の test1: $4800 から始まるプログラムが字を出す`` () =
    let shown = nametable "test1.nes"

    // test1.c の put_str。文字から $20 を引いたタイルを置く
    let want =
        [ 2, "HELLO, WORLD!"
          4, "THIS CODE PRINTS SOME TEXT"
          5, "USING ASCII-ENCODED CHARACTER"
          6, "SET WITH CAPITAL LETTERS ONLY"
          8, "TO USE CHR MORE EFFICIENTLY"
          9, "YOU'D NEED A CUSTOM ENCODING"
          10, "AND A CONVERSION TABLE" ]

    [ for row, _ in want ->
          row,
          shown.[row * 32 .. row * 32 + 31]
          |> Array.map (fun tile -> char (tile + 0x20uy))
          |> System.String
          |> fun s -> s.Trim() ]
    |> should equal want

/// $40-$FE の各ページの頭を読み、ROM があれば偶数、無ければ奇数のタイルを $2180 から並べる。
/// $47 までは $3E と $3F、$48 からは $3C と $3D。PRG は 32 KB なので $80 からだけ ROM がある
[<RomFact("nrom368/fail368.nes"); Trait("Category", "Rom")>]
let ``nrom368 の fail368: PRG 32 KB は $4800-$7FFF に出てこない`` () =
    let want =
        [| for page in 0x40..0xFE ->
               if page < 0x48 then 0x3Fuy
               elif page < 0x80 then 0x3Duy
               else 0x3Cuy |]

    (nametable "fail368.nes").[0x180 .. 0x180 + want.Length - 1]
    |> should equal want
