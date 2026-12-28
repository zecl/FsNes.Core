module FsNes.Core.Tests.Unit.Mapper.Mapper210Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// Namco 175 / 340（iNES mapper 210。submapper 1 = 175、2 = 340）。N163（19）と同じ $8000-$BFFF の CHR 1KB x8 と $E000-$F7FF の PRG 8KB x3 を持つが、
// $C000-$DFFF は NT の選択ではない（175 は PRG-RAM の有効化、340 は無し）。
// 出典: NESdev INES_Mapper_210。340 のミラーは 0=A, 1=V, 2=B, 3=H。

/// PRG 128KB（8KB x16・各先頭=バンク番号）+ CHR 128KB（1KB x128・各先頭=バンク番号）。
let private mkCart (sub: int option) (mirror: NametableMirror) =
    { Header =
        { Mapper = 210
          PrgBanks = 8
          ChrBanks = 16
          Mirror = mirror
          HasBattery = false
          HasTrainer = false
          Submapper = sub }
      PrgRom = Array.init (16 * 0x2000) (fun i -> if i % 0x2000 = 0 then byte (i / 0x2000) else 0uy)
      ChrRom = Array.init (128 * 0x400) (fun i -> if i % 0x400 = 0 then byte (i / 0x400) else 0uy)
      PrgRam = Array.zeroCreate 0x2000 }

let private create cart = (Mapper.create cart).Value

let private variantOf (st: MapperState) =
    match st with
    | Namco210 s -> s.Variant
    | other -> failwithf "Namco210 でない: %A" other

[<Fact>]
let ``submapper 1 は 175、2 は 340、無しは 175 として生成される`` () =
    variantOf (create (mkCart (Some 1) Vertical)) |> should equal Mapper210.Namco175
    variantOf (create (mkCart (Some 2) Vertical)) |> should equal Mapper210.Namco340
    variantOf (create (mkCart None Vertical)) |> should equal Mapper210.Namco175

[<Fact>]
let ``$8000-$BFFF の $800 刻みが CHR 1KB x8`` () =
    let cart = mkCart (Some 2) Vertical

    let st =
        [ 0..7 ]
        |> List.fold (fun s i -> Mapper.cpuWrite s cart (uint16 (0x8000 + i * 0x800)) (byte (10 + i))) (create cart)

    Mapper.chrBankOffsets st cart
    |> should equal (Array.init 8 (fun i -> (10 + i) * 0x400))

[<Fact>]
let ``$E000 / $E800 / $F000 が PRG 8KB x3、$E000 窓は最終バンク固定`` () =
    let cart = mkCart (Some 2) Vertical
    let st = Mapper.cpuWrite (create cart) cart 0xE000us 0xC3uy // 上位 2bit はミラー
    let st = Mapper.cpuWrite st cart 0xE800us 5uy
    let st = Mapper.cpuWrite st cart 0xF000us 7uy

    [ 0x8000us; 0xA000us; 0xC000us; 0xE000us ]
    |> List.map (Mapper.cpuRead st cart)
    |> should equal [ 3uy; 5uy; 7uy; 15uy ]

[<Fact>]
let ``340 は $E000 bit6-7 でミラーを選ぶ（0=1 画面 A / 1=縦 / 2=1 画面 B / 3=横）`` () =
    let cart = mkCart (Some 2) Vertical

    [ 0x00uy; 0x40uy; 0x80uy; 0xC0uy ]
    |> List.map (fun v -> Mapper.currentMirror (Mapper.cpuWrite (create cart) cart 0xE000us v) cart)
    |> should equal [ SingleScreenLower; Vertical; SingleScreenUpper; Horizontal ]

[<Fact>]
let ``175 のミラーはヘッダ固定で、$E000 bit6-7 を無視する`` () =
    let cart = mkCart (Some 1) Horizontal
    let st = Mapper.cpuWrite (create cart) cart 0xE000us 0x40uy
    Mapper.currentMirror st cart |> should equal Horizontal

[<Fact>]
let ``175 の PRG-RAM は $C000 bit0 で有効になる。340 は持たない`` () =
    let c175 = mkCart (Some 1) Vertical
    Mapper.prgRamEnabled (create c175) |> should equal false

    Mapper.prgRamEnabled (Mapper.cpuWrite (create c175) c175 0xC000us 1uy)
    |> should equal true

    Mapper.prgRamEnabled (Mapper.cpuWrite (Mapper.cpuWrite (create c175) c175 0xC000us 1uy) c175 0xC000us 0uy)
    |> should equal false

    let c340 = mkCart (Some 2) Vertical

    Mapper.prgRamEnabled (Mapper.cpuWrite (create c340) c340 0xC000us 1uy)
    |> should equal false

[<Fact>]
let ``$C000-$DFFF に書いてもネームテーブルは本体の VRAM のまま（N163 のように CHR-ROM へ向かない）`` () =
    let cart = mkCart (Some 1) Vertical
    let pb = PpuBus(cart.ChrRom, cart.Header.Mirror)
    let bus = FsNes.Core.Bus.Bus.create cart (create cart) (PpuState.create ()) pb

    let bus =
        [ 0xC000us; 0xC800us; 0xD000us; 0xD800us ]
        |> List.fold (fun b a -> FsNes.Core.Bus.Bus.write b a 0x05uy) bus

    ignore bus
    pb.Write(0x2000us, 0x11uy)
    pb.Write(0x2400us, 0x22uy)

    [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ]
    |> List.map pb.Read
    |> should equal [ 0x11uy; 0x22uy; 0x11uy; 0x22uy ]

[<Fact>]
let ``ヘッダが 19 の ちびまる子ちゃん / ワギャンランド 2 を 210 の 175 / 340 に補正する`` () =
    HeaderOverride.lookupMapper 0x0C47946Du |> should equal (Some 210)
    HeaderOverride.lookupSubmapper 0x0C47946Du |> should equal (Some 1)
    HeaderOverride.lookupMapper 0x1DC0F740u |> should equal (Some 210)
    HeaderOverride.lookupSubmapper 0x1DC0F740u |> should equal (Some 2)

[<Fact>]
let ``save state を往復すると variant / banking / ミラー / PRG-RAM の有効が残る`` () =
    let cart = mkCart (Some 2) Vertical
    let st = Mapper.cpuWrite (create cart) cart 0x9000us 42uy
    let st = Mapper.cpuWrite st cart 0xE000us 0x85uy
    let st = Mapper.cpuWrite st cart 0xF000us 9uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create cart)) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st

[<Fact>]
let ``175 の PRG-RAM の有効も save state を往復する`` () =
    let cart = mkCart (Some 1) Vertical
    let st = Mapper.cpuWrite (create cart) cart 0xC000us 1uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create cart)) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
