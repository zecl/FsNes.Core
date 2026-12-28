module FsNes.Core.Tests.Integration.Mapper.Mapper185BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

// 切り離したパターンの読みは open bus で、D0 のプルアップにより 0x01 になる。
// 出典: NESdev CNROM の Mapper 185 の節。submapper 0 は、リセット後の $2007 の最初の 2 回が $FF。

let private mkCartSub mapper (sub: int option) =
    { Header =
        { Mapper = mapper
          PrgBanks = 2
          ChrBanks = 1
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = sub }
      PrgRom = Array.init (32 * 1024) (fun i -> byte (i / 0x2000))
      ChrRom = Array.init (8 * 1024) (fun i -> byte (0x40 + (i / 0x400)))
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkCart mapper = mkCartSub mapper (Some 7)

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus, ppuBus

[<Fact>]
let ``Mapper.create(185) は CnromProtect case を返す`` () =
    match Mapper.create (mkCart 185) with
    | Some(CnromProtect _) -> ()
    | other -> failwithf "expected CnromProtect, got %A" other

[<Fact>]
let ``Bus(185): submapper 7 で CS=3 を書くと CHR-ROM が読める`` () =
    let bus0, ppuBus = mkBus (mkCart 185)
    let _ = Bus.write bus0 0x8000us 0x03uy
    ppuBus.Read(0x0000us) |> should equal 0x40uy
    ppuBus.Read(0x1C00us) |> should equal 0x47uy

[<Fact>]
let ``Bus(185): CS が違う値を書くとパターン読みが open bus(0x01) になる`` () =
    let bus0, ppuBus = mkBus (mkCart 185)
    let _ = Bus.write bus0 0x8000us 0x00uy

    ppuBus.Read(0x0000us) |> should equal 0x01uy
    ppuBus.Read(0x0800us) |> should equal 0x01uy
    ppuBus.Read(0x1FFFus) |> should equal 0x01uy

[<Fact>]
let ``Bus(185): 下位 2 bit が 3 なら上位 bit に関係なく読める`` () =
    let bus0, ppuBus = mkBus (mkCart 185)
    let _ = Bus.write bus0 0x8000us 0x33uy
    ppuBus.Read(0x0000us) |> should equal 0x40uy
    ppuBus.Read(0x1C00us) |> should equal 0x47uy

[<Fact>]
let ``Bus(185): protect は往復できる（解除で元の CHR に戻る）`` () =
    let bus0, ppuBus = mkBus (mkCart 185)
    let bus1 = Bus.write bus0 0x8000us 0x00uy // protect ON
    ppuBus.Read(0x0000us) |> should equal 0x01uy
    let bus2 = Bus.write bus1 0x8000us 0x33uy // OFF
    ppuBus.Read(0x0000us) |> should equal 0x40uy
    let _ = Bus.write bus2 0x8000us 0x12uy // CS=3 以外で再び ON
    ppuBus.Read(0x0000us) |> should equal 0x01uy

[<Fact>]
let ``Bus(185): protect 中でもネームテーブル / パレットは読める`` () =
    let bus0, ppuBus = mkBus (mkCart 185)
    let _ = Bus.write bus0 0x8000us 0x00uy

    ppuBus.Write(0x2000us, 0x55uy)
    ppuBus.Read(0x2000us) |> should equal 0x55uy
    ppuBus.Write(0x3F01us, 0x2Auy)
    ppuBus.Read(0x3F01us) |> should equal 0x2Auy

[<Fact>]
let ``Bus(185): PRG は protect の影響を受けない`` () =
    let bus0, _ = mkBus (mkCart 185)
    let bus1 = Bus.write bus0 0x8000us 0x00uy
    let _, v8 = Bus.read bus1 0x8000us
    let _, vE = Bus.read bus1 0xE000us
    v8 |> should equal 0uy
    vE |> should equal 3uy

[<Fact>]
let ``Bus(NROM): 185 以外は protect が立たず CHR が普通に読める`` () =
    let cart = mkCart 0
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x8000us 0x00uy
    ppuBus.Read(0x0000us) |> should equal 0x40uy
    ppuBus.Read(0x1FFFus) |> should equal 0x47uy

[<Fact>]
let ``Bus(CNROM=3): protect 無しの CNROM は値を書いても CHR が読める`` () =
    let cart = mkCart 3
    let bus0, ppuBus = mkBus cart
    let _ = Bus.write bus0 0x8000us 0x00uy
    ppuBus.Read(0x0000us) |> should equal 0x40uy

[<Fact>]
let ``Bus(185): submapper 0 は $2007 の最初の 2 回だけ $FF を返し、3 回目から CHR を読む`` () =
    let bus0, _ = mkBus (mkCartSub 185 None)

    let readAt (b: BusState) (cycle: int) =
        b.Ppu.Cycle <- cycle
        Bus.read b 0x2007us

    let readData (b: BusState) (cycle: int) =
        let b1 = Bus.write b 0x2006us 0x00uy
        let b2 = Bus.write b1 0x2006us 0x00uy
        let b3, _ = readAt b2 cycle
        readAt b3 (cycle + 10)

    let bus1, first = readData bus0 20
    first |> should equal 0xFFuy
    let _, second = readData bus1 40
    second |> should equal 0x40uy

[<Fact>]
let ``Bus(185): 同じドットで続けた $2007 読みは数えない`` () =
    let bus0, _ = mkBus (mkCartSub 185 None)
    bus0.Ppu.Cycle <- 20
    let bus1, _ = Bus.read bus0 0x2007us
    let bus2, _ = Bus.read bus1 0x2007us
    bus2.Ppu.Cycle <- 40
    let _, second = Bus.read bus2 0x2007us
    second |> should equal 0xFFuy

let private crcTable =
    Array.init 256 (fun n ->
        let mutable c = uint32 n

        for _ in 0..7 do
            c <-
                if c &&& 1u <> 0u then
                    0xEDB88320u ^^^ (c >>> 1)
                else
                    c >>> 1

        c)

let private crcRegister (data: byte[]) (count: int) : uint32 =
    let mutable c = 0xFFFFFFFFu

    for i in 0 .. count - 1 do
        c <- (c >>> 8) ^^^ crcTable.[int ((c ^^^ uint32 data.[i]) &&& 0xFFu)]

    c

/// 末尾 4 バイトを書き換えて、全体の CRC32 を target にする
let private forceCrc32 (target: uint32) (data: byte[]) : unit =
    let byTopByte = Array.zeroCreate<int> 256

    for j in 0..255 do
        byTopByte.[int (crcTable.[j] >>> 24)] <- j

    let mutable r = target ^^^ 0xFFFFFFFFu

    for _ in 0..3 do
        let j = byTopByte.[int (r >>> 24)]
        r <- ((r ^^^ crcTable.[j]) <<< 8) ||| uint32 j

    let patch = r ^^^ crcRegister data (data.Length - 4)

    for k in 0..3 do
        data.[data.Length - 4 + k] <- byte ((patch >>> (8 * k)) &&& 0xFFu)

[<Fact>]
let ``iNES 1.0 で mapper 3 と書かれた Othello は 185 の submapper 6 になり、下位 2 bit が 2 のときだけ CHR が読める`` () =
    let content = Array.init (32 * 1024 + 8 * 1024) (fun i -> byte (i * 7))
    forceCrc32 0x87D7CAF0u content

    HeaderOverride.contentCrc32 content.[.. 32 * 1024 - 1] content.[32 * 1024 ..]
    |> should equal 0x87D7CAF0u

    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy
           2uy
           1uy
           0x31uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    match INes.parse (Array.append header content) with
    | Error e -> failwithf "parse failed: %A" e
    | Ok cart ->
        cart.Header.Mapper |> should equal 185
        cart.Header.Submapper |> should equal (Some 6)
        cart.Header.Mirror |> should equal Horizontal
        let bus0, ppuBus = mkBus cart
        let chr0 = cart.ChrRom.[0]
        let bus1 = Bus.write bus0 0x8000us 0x02uy
        ppuBus.Read(0x0000us) |> should equal chr0
        let _ = Bus.write bus1 0x8000us 0x00uy
        ppuBus.Read(0x0000us) |> should equal 0x01uy
