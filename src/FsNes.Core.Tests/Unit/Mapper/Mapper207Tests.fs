module FsNes.Core.Tests.Unit.Mapper.Mapper207Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Emulator

// Taito X1-005 の 207 版（不動明王伝）。banking は 80 と同じで、ネームテーブルだけが違う。
// $7EF0 bit7 が $2000 / $2400、$7EF1 bit7 が $2800 / $2C00 の CIRAM（A / B）を選び、$7EF6 のミラーは無視される。
// 出典: NESdev INES_Mapper_207。

let private mkCart (mapper: int) =
    { Header =
        { Mapper = mapper
          PrgBanks = 16
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate (16 * 0x4000)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 0x2000 }

let private mkBus (cart: Cartridge) =
    let pb = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart (Mapper.create cart).Value (PpuState.create ()) pb, pb

let private nts = [ 0x2000us; 0x2400us; 0x2800us; 0x2C00us ]

/// 4 枚に別々の値を書いてから読み直す。同じ CIRAM を指す枠は、後に書いた値で揃う。
let private layout (pb: PpuBus) =
    for i, a in List.indexed nts do
        pb.Write(a, byte (0x10 + i))

    nts |> List.map pb.Read

[<Fact>]
let ``mapper 207 は TaitoX1005 として生成される`` () =
    match Mapper.create (mkCart 207) with
    | Some(TaitoX1005 _) -> ()
    | other -> failwithf "mapper 207 が TaitoX1005 に解決されない: %A" other

[<Fact>]
let ``$7EF0 bit7 が上の段、$7EF1 bit7 が下の段の CIRAM を選ぶ`` () =
    let bus, pb = mkBus (mkCart 207)
    let bus = Bus.write bus 0x7EF0us 0x80uy
    let bus = Bus.write bus 0x7EF1us 0x00uy
    layout pb |> should equal [ 0x11uy; 0x11uy; 0x13uy; 0x13uy ]
    // 上の段は B、下の段は A。A を指す枠を下の段へ切り替えると、上の段と同じ中身が見える。
    Bus.write bus 0x7EF0us 0x00uy |> ignore
    pb.Read 0x2000us |> should equal 0x13uy

[<Fact>]
let ``$7EF6 のミラーは無視される`` () =
    let bus, pb = mkBus (mkCart 207)
    let bus = Bus.write bus 0x7EF1us 0x80uy
    Bus.write bus 0x7EF6us 0x01uy |> ignore
    layout pb |> should equal [ 0x11uy; 0x11uy; 0x13uy; 0x13uy ]

[<Fact>]
let ``mapper 80 は $7EF0 bit7 でネームテーブルが変わらない（ヘッダの縦ミラーのまま）`` () =
    let bus, pb = mkBus (mkCart 80)
    Bus.write bus 0x7EF0us 0x80uy |> ignore
    layout pb |> should equal [ 0x12uy; 0x13uy; 0x12uy; 0x13uy ]

[<Fact>]
let ``ヘッダが 80 の 不動明王伝 を 207 に補正する`` () =
    HeaderOverride.lookupMapper 0x7678F1D5u |> should equal (Some 207)

[<Fact>]
let ``save state を往復してもネームテーブルの割り当てが残る`` () =
    let cart = mkCart 207

    match Mapper.applyTaitoX1005Write (Mapper.create cart).Value cart 0x7EF1us 0x80uy with
    | ValueNone -> failwith "207 が $7EF1 を受けない"
    | ValueSome st ->
        let m = NesMachine.fromCartridge cart st
        (NesMachine.ppuBus m).Write(0x2800us, 0x5Auy)

        match SaveState.applyDto (NesMachine.fromCartridge cart (Mapper.create cart).Value) (SaveState.toDto m) with
        | Error e -> failwith e
        | Ok loaded ->
            let pb2 = NesMachine.ppuBus loaded
            pb2.Read 0x2C00us |> should equal 0x5Auy
            pb2.Write(0x2000us, 0x01uy)
            pb2.Read 0x2800us |> should equal 0x5Auy
