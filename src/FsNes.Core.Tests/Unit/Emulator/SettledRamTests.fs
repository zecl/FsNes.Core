module FsNes.Core.Tests.Unit.Emulator.SettledRamTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator

// NMI の頭で $10、コマの切れ目をまたぐ長い待ちのあとで $11 を 1 増やして RTI する NROM-128。主ループは渡した命令をくり返す。IRQ と BRK はすぐ戻る
let private romWith (mainLoop: int list) : byte[] =
    let prg = Array.zeroCreate<byte> 0x4000

    let code (at: int) (bytes: int list) =
        bytes |> List.iteri (fun i b -> prg.[at - 0xC000 + i] <- byte b)

    // SEI・CLD・LDX #$FF・TXS・VBlank を 2 回待つ・NMI を許す・JMP 自分
    code
        0xC000
        [ 0x78
          0xD8
          0xA2
          0xFF
          0x9A
          0x2C
          0x02
          0x20
          0x10
          0xFB
          0x2C
          0x02
          0x20
          0x10
          0xFB ]

    code 0xC00F ([ 0xA9; 0x80; 0x8D; 0x00; 0x20 ] @ mainLoop @ [ 0x4C; 0x14; 0xC0 ])
    code 0xC040 [ 0x40 ]
    // INC $10・(LDY #4 / LDX #$FF / DEX / BNE / DEY / BNE) で約 5000 サイクル待つ・INC $11・RTI
    code
        0xC020
        [ 0xE6
          0x10
          0xA0
          0x04
          0xA2
          0xFF
          0xCA
          0xD0
          0xFD
          0x88
          0xD0
          0xF8
          0xE6
          0x11
          0x40 ]
    // NMI・RESET・IRQ のベクタ
    code 0xFFFA [ 0x20; 0xC0; 0x00; 0xC0; 0x40; 0xC0 ]

    Array.concat
        [ [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 1uy; 1uy |]
          Array.zeroCreate 10
          prg
          Array.zeroCreate 0x2000 ]

let private rom = romWith []

let private runRom (rom: byte[]) (frames: int) : (byte * byte * byte * byte) list =
    let e =
        match NesEmulator.LoadRomBytes rom with
        | Ok e -> e
        | Error x -> failwithf "%A" x

    let ie = e :> IEmulator

    [ for _ in 1..frames do
          ie.RunFrame()
          let live = NesMachine.ram e.Machine
          let settled = NesMachine.settledRam e.Machine
          yield live.[0x10], live.[0x11], settled.[0x10], settled.[0x11] ]
    |> List.skip 10

let private run (frames: int) = runRom rom frames

[<Fact>]
let ``コマの切れ目は NMI の途中にかかり、いまの RAM では頭と終わりの書き込みがずれる`` () =
    run 60 |> List.forall (fun (a, b, _, _) -> a = b) |> should equal false

[<Fact>]
let ``NMI から戻りきったところの写しでは、頭と終わりの書き込みがそろい、毎コマ 1 ずつ進む`` () =
    let rows = run 60
    rows |> List.forall (fun (_, _, a, b) -> a = b) |> should equal true

    rows
    |> List.pairwise
    |> List.map (fun ((_, _, a, _), (_, _, b, _)) -> int b - int a)
    |> List.distinct
    |> should equal [ 1 ]

[<Fact>]
let ``BRK の途中で NMI に横取りされても、写しは毎コマ 1 ずつ進む`` () =
    runRom (romWith [ 0x00; 0x00 ]) 60
    |> List.pairwise
    |> List.map (fun ((_, _, a, _), (_, _, b, _)) -> int b - int a)
    |> List.distinct
    |> should equal [ 1 ]

[<Fact>]
let ``poke で書いた値はいまの RAM にすぐ出て、写しを捨てたあとは写しの代わりにいまの RAM を見せる`` () =
    let e =
        match NesEmulator.LoadRomBytes rom with
        | Ok e -> e
        | Error x -> failwithf "%A" x

    let ie = e :> IEmulator

    for _ in 1..20 do
        ie.RunFrame()

    NesMachine.poke e.Machine 0x07FCus 0xA5uy |> should equal true
    (NesMachine.ramView e.Machine).[0x07FC] |> should equal 0xA5uy
    (NesMachine.settledRam e.Machine).[0x07FC] |> should equal 0uy

    NesMachine.forgetSettled e.Machine
    (NesMachine.settledRam e.Machine).[0x07FC] |> should equal 0xA5uy

let private powered () =
    match NesEmulator.LoadRomBytes rom with
    | Ok e -> e
    | Error x -> failwithf "%A" x

/// 20 コマ進めてから、いまの RAM にだけ書く。写しといまの RAM が違う形にする
let private settledApart () =
    let e = powered ()

    for _ in 1..20 do
        (e :> IEmulator).RunFrame()

    NesMachine.poke e.Machine 0x07FCus 0xA5uy |> ignore
    e

[<Fact>]
let ``ステートに写しも入り、読んだ直後の写しが保存したときと同じになる`` () =
    let e = settledApart ()
    let saved = (e :> ISaveState).SaveState()
    let before = (NesMachine.settledRam e.Machine).[0x07FC]
    before |> should equal 0uy

    let back = powered ()
    (back :> ISaveState).LoadState saved
    (NesMachine.settledRam back.Machine).[0x07FC] |> should equal before
    (NesMachine.ramView back.Machine).[0x07FC] |> should equal 0xA5uy

[<Fact>]
let ``写しの無い前の形のステートも読め、そのときはいまの RAM を見せる`` () =
    let e = settledApart ()

    let node =
        System.Text.Json.Nodes.JsonNode.Parse(System.Text.Encoding.UTF8.GetString((e :> ISaveState).SaveState()))
        |> nonNull
        |> _.AsObject()

    for k in [ "Settled"; "HasSettled"; "NmiDepth" ] do
        node.Remove k |> ignore

    let back = powered ()
    (back :> ISaveState).LoadState(System.Text.Encoding.UTF8.GetBytes(node.ToJsonString()))
    (NesMachine.settledRam back.Machine).[0x07FC] |> should equal 0xA5uy

[<Fact>]
let ``ロールバックの控え（DTO）でも写しが入り、使い回した入れ物から戻した直後の写しが控え直したときと同じになる`` () =
    let e = settledApart ()
    let first = e.SaveStateDto()
    (NesMachine.settledRam e.Machine).[0x07FC] |> should equal 0uy

    // 1 コマ回すと、いまの RAM に書いた値が写しに入る。そのあと、いまの RAM にだけ別の値を書く
    (e :> IEmulator).RunFrame()
    (NesMachine.settledRam e.Machine).[0x07FC] |> should equal 0xA5uy
    NesMachine.poke e.Machine 0x07FCus 0x5Auy |> should equal true
    let kept = e.SaveStateDtoReusing first

    let back = powered ()
    back.LoadStateDto kept
    (NesMachine.settledRam back.Machine).[0x07FC] |> should equal 0xA5uy
    (NesMachine.ramView back.Machine).[0x07FC] |> should equal 0x5Auy

[<Fact>]
let ``NMI の途中で保存したステートから続けても、写しは続けて回したときと同じに進む`` () =
    let e = powered ()

    for _ in 1..20 do
        (e :> IEmulator).RunFrame()

    let live = NesMachine.ram e.Machine
    Assert.NotEqual(live.[0x10], live.[0x11])

    let back = powered ()
    (back :> ISaveState).LoadState((e :> ISaveState).SaveState())

    for _ in 1..5 do
        (e :> IEmulator).RunFrame()
        (back :> IEmulator).RunFrame()
        let kept = NesMachine.settledRam e.Machine
        let loaded = NesMachine.settledRam back.Machine
        Assert.Equal((kept.[0x10], kept.[0x11]), (loaded.[0x10], loaded.[0x11]))
