module FsNes.Core.Tests.Unit.Bus.CheatTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Bus
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.PadRom

let private ok r =
    match r with
    | Ok x -> x
    | Error e -> failwith e

let private code (a: uint16) (v: byte) (cmp: byte voption) =
    { Address = a
      Value = v
      Compare = cmp }

// 値は NESdev wiki の Game Genie の例と、スーパーマリオの「SXIOPO」（$91D9 を LDA にして残り人数を減らさない）
[<Theory>]
[<InlineData("SXIOPO", 0x91D9, 0xAD)>]
[<InlineData("GOSSIP", 0xD1DD, 0x14)>]
[<InlineData("AAAAAA", 0x8000, 0x00)>]
[<InlineData("sxiopo", 0x91D9, 0xAD)>]
let ``6 文字のゲームジーニーを解読する`` (text: string, address: int, value: int) =
    Cheat.decodeGameGenie text
    |> ok
    |> should equal (code (uint16 address) (byte value) ValueNone)

[<Fact>]
let ``8 文字のゲームジーニーは比較値つきになる`` () =
    Cheat.decodeGameGenie "ZEXPYGLA"
    |> ok
    |> should equal (code 0x94A7us 0x02uy (ValueSome 0x03uy))

[<Fact>]
let ``番地:値 の形は RAM を固定するコードになる`` () =
    Cheat.parse "0050:09" |> ok |> should equal (code 0x0050us 0x09uy ValueNone)
    Cheat.parse "$7f:ff" |> ok |> should equal (code 0x007Fus 0xFFuy ValueNone)

[<Theory>]
[<InlineData("SXIOP")>]
[<InlineData("SXIOPOS")>]
[<InlineData("SXIOPB")>]
[<InlineData("")>]
[<InlineData("12345:00")>]
[<InlineData("0050:100")>]
[<InlineData("00G0:01")>]
[<InlineData("0050:")>]
[<InlineData("a:b:c")>]
let ``壊れたコードは Error で返し、落ちない`` (text: string) =
    Cheat.parse text |> Result.isError |> should equal true

[<Fact>]
let ``保存した行は、有効と無効を持って読み戻せ、読めない行は飛ばす`` () =
    let lines =
        [ Cheat.formatLine "SXIOPO" true
          Cheat.formatLine "0050:09" false
          "+BROKEN"
          "なにか" ]

    Cheat.parseLines lines |> should equal [ "SXIOPO", true; "0050:09", false ]

let private machine () =
    match NesEmulator.LoadRomBytes(rom ()) with
    | Ok e -> e
    | Error err -> failwithf "load failed: %A" err

let private read (e: NesEmulator) (a: uint16) = NesMachine.read e.Machine a

[<Fact>]
let ``置き換えは CPU の読み出しだけで、比較値が違えば元の値のまま`` () =
    let e = machine ()
    let original = read e 0x8000us
    e.SetCheats [| code 0x8000us 0x42uy ValueNone |]
    read e 0x8000us |> should equal 0x42uy
    // デバッガの表示（peek）は ROM の値のまま
    NesMachine.peek e.Machine 0x8000us |> should equal original
    e.SetCheats [| code 0x8000us 0x42uy (ValueSome(original + 1uy)) |]
    read e 0x8000us |> should equal original
    e.SetCheats [| code 0x8000us 0x42uy (ValueSome original) |]
    read e 0x8000us |> should equal 0x42uy
    e.SetCheats [||]
    read e 0x8000us |> should equal original

[<Fact>]
let ``RAM の固定はミラーの番地の読み出しにも効く`` () =
    let e = machine ()
    e.SetCheats [| code 0x0012us 0x07uy ValueNone |]
    read e 0x0012us |> should equal 0x07uy
    read e 0x0812us |> should equal 0x07uy
    read e 0x1812us |> should equal 0x07uy

let private run (e: NesEmulator) (frames: int) =
    for _ in 1..frames do
        (e :> IEmulator).RunFrame()

[<Fact>]
let ``RAM を 0 に固定すると、NMI の INC $12 が 1 から先へ進まない`` () =
    let free = machine ()
    run free 60
    NesMachine.peek free.Machine 0x12us |> should be (greaterThan 50uy)

    let frozen = machine ()
    frozen.SetCheats [| code 0x0012us 0x00uy ValueNone |]
    run frozen 60
    // INC は固定した 0 を読んで 1 を書く。書いた値は RAM に残るが、次に読むとまた 0
    NesMachine.peek frozen.Machine 0x12us |> should equal 1uy

// NMI の INC $12（$803C: E6 12）の番地の 1 バイト目を $13 に替えると、数えるのが $13 になる
[<Fact>]
let ``ROM の読み出しを置き換えると、命令の番地が変わる`` () =
    let e = machine ()
    read e 0x803Cus |> should equal 0xE6uy
    read e 0x803Dus |> should equal 0x12uy
    e.SetCheats [| code 0x803Dus 0x13uy (ValueSome 0x12uy) |]
    run e 60
    NesMachine.peek e.Machine 0x12us |> should equal 0uy
    NesMachine.peek e.Machine 0x13us |> should be (greaterThan 50uy)

[<Fact>]
let ``チートはセーブステートに載らず、ロードしても表は残る`` () =
    let plain = machine ()
    let cheated = machine ()
    cheated.SetCheats [| code 0x0012us 0x00uy ValueNone |]
    let s1 = (plain :> ISaveState).SaveState()
    let s2 = (cheated :> ISaveState).SaveState()
    s2 |> should equal s1
    // $12 が数え進んだ状態をロードしても、読み出しは固定した 0 のまま
    run plain 60
    NesMachine.peek plain.Machine 0x12us |> should be (greaterThan 50uy)
    (cheated :> ISaveState).LoadState((plain :> ISaveState).SaveState())
    NesMachine.peek cheated.Machine 0x12us |> should be (greaterThan 50uy)
    read cheated 0x0012us |> should equal 0uy
