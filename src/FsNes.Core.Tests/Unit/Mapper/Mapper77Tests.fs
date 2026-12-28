module FsNes.Core.Tests.Unit.Mapper.Mapper77Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// Irem LROG017（iNES mapper 77・ナポレオン戦記）。$8000-$FFFF [CCCC PPPP]: P = PRG 32KB、C = CHR-ROM 2KB（$0000-$07FF）。
// $0800-$1FFF はカートの CHR-RAM 6KB で固定、ネームテーブルは 4 画面（NT2 / NT3 はカートの RAM 2KB）。
// 出典: NESdev INES_Mapper_077。

/// PRG 128KB（32KB×4・各先頭=バンク番号）+ CHR-ROM 32KB（2KB×16・各先頭=バンク番号）＝実サイズ。
let private mkCart () =
    let prg = Array.zeroCreate<byte> (4 * 0x8000)

    for b in 0..3 do
        prg.[b * 0x8000] <- byte b

    let chr = Array.zeroCreate<byte> (16 * 0x800)

    for b in 0..15 do
        chr.[b * 0x800] <- byte (0x40 + b)

    { Header =
        { Mapper = 77
          PrgBanks = 8
          ChrBanks = 4
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = chr
      PrgRam = Array.zeroCreate 0 }

let private machine () =
    let cart = mkCart ()
    NesMachine.fromCartridge cart (Mapper.create cart).Value

[<Fact>]
let ``mapper 77 は IremLrog017 として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(IremLrog017 _) -> ()
    | other -> failwithf "mapper 77 が IremLrog017 に解決されない: %A" other

[<Fact>]
let ``下位 4bit が PRG 32KB、上位 4bit が $0000 の CHR 2KB`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x52uy
    Mapper.cpuRead st cart 0x8000us |> should equal 2uy
    let offs = Mapper.chrBankOffsets st cart
    offs.[0] |> should equal (5 * 0x800)
    offs.[1] |> should equal (5 * 0x800 + 0x400)

[<Fact>]
let ``$0000-$07FF は ROM で書けず、$0800-$1FFF は RAM で書ける`` () =
    let m = machine ()
    let pb = NesMachine.ppuBus m
    pb.Write(0x0000us, 0x99uy)
    pb.Write(0x0800us, 0x11uy)
    pb.Write(0x1FFFus, 0x22uy)
    pb.Read 0x0000us |> should equal 0x40uy
    pb.Read 0x0800us |> should equal 0x11uy
    pb.Read 0x1FFFus |> should equal 0x22uy

[<Fact>]
let ``ネームテーブルは 4 画面（4 枚とも別の中身を持てる）`` () =
    let m = machine ()
    let pb = NesMachine.ppuBus m

    for i, a in List.indexed [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ] do
        pb.Write(a, byte (0xA0 + i))

    [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ]
    |> List.map pb.Read
    |> should equal [ 0xA0uy; 0xA1uy; 0xA2uy; 0xA3uy ]

[<Fact>]
let ``CPU からバンクを切り替えたあとも 4 画面のまま`` () =
    // マッパーへの書き込みのたびに Bus が NT source を push し直す。そこで Clear に落ちると 4 画面が消える。
    let cart = mkCart ()
    let pb = PpuBus(cart.ChrRom, cart.Header.Mirror, 8192, Mapper77.CartRamSize)

    let bus =
        FsNes.Core.Bus.Bus.create cart (Mapper.create cart).Value (PpuState.create ()) pb

    FsNes.Core.Bus.Bus.write bus 0x8000us 0x31uy |> ignore
    // 4 枚とも違う値。ヘッダの横ミラーに落ちると $2000=$2400 / $2800=$2C00 になって区別できなくなる。
    let nts = [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ]

    for i, a in List.indexed nts do
        pb.Write(a, byte (0x10 + i))

    nts |> List.map pb.Read |> should equal [ 0x10uy; 0x11uy; 0x12uy; 0x13uy ]

[<Fact>]
let ``CHR-RAM を書いても CHR-RAM 側のネームテーブルと重ならない`` () =
    let m = machine ()
    let pb = NesMachine.ppuBus m
    pb.Write(0x2800us, 0x5Auy)

    for a in 0x0800..0x1FFF do
        pb.Write(uint16 a, 0x00uy)

    pb.Read 0x2800us |> should equal 0x5Auy

[<Fact>]
let ``save state に載る CHR はカートの RAM 8KB だけ（ROM 32KB は載らない）`` () =
    (NesMachine.ppuBus (machine ())).SnapshotChr().Length |> should equal 0x2000

[<Fact>]
let ``save state を往復すると CHR-RAM とカートのネームテーブルが残る`` () =
    let cart = mkCart ()

    let m =
        NesMachine.fromCartridge cart (Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x31uy)

    let pb = NesMachine.ppuBus m
    pb.Write(0x0C00us, 0x77uy)
    pb.Write(0x2C10us, 0x66uy)

    match SaveState.applyDto (NesMachine.fromCartridge cart (Mapper.create cart).Value) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded ->
        let pb2 = NesMachine.ppuBus loaded
        pb2.Read 0x0C00us |> should equal 0x77uy
        pb2.Read 0x2C10us |> should equal 0x66uy
        pb2.Read 0x0000us |> should equal 0x43uy

        match NesMachine.mapper loaded with
        | IremLrog017 s -> (s.PrgBank, s.ChrBank) |> should equal (1, 3)
        | other -> failwithf "IremLrog017 でなくなった: %A" other
