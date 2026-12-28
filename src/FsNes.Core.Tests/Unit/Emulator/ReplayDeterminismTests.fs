module FsNes.Core.Tests.Unit.Emulator.ReplayDeterminismTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.PadRom

let private play (inputs: byte[]) (drain: bool) : NesEmulator =
    let e =
        match NesEmulator.LoadRomBytes(rom ()) with
        | Ok e -> e
        | Error err -> failwithf "load failed: %A" err

    let ie = e :> IEmulator

    for b in inputs do
        ie.SetInput(0, b)
        ie.RunFrame()

        if drain then
            ie.DrainAudio() |> ignore

    e

let private state (e: NesEmulator) = (e :> ISaveState).SaveState()
let private ram (e: NesEmulator) (addr: uint16) = NesMachine.peek e.Machine addr

[<Fact>]
let ``プログラムが NMI のたびにパッドを読んでいる（この試験の前提）`` () =
    let e = play (Array.append (Array.zeroCreate 59) [| 0x01uy |]) true
    // 60 コマで NMI は少なくとも 50 回。最後のコマで A だけを押したので、A が bit7 に来る。
    int (ram e 0x12us) |> should be (greaterThan 50)
    ram e 0x10us |> should equal 0x80uy

[<Fact>]
let ``同じ入力列なら、別のインスタンスでも状態がビット一致する`` () =
    let ins = inputs 12345u 300
    state (play ins true) |> should equal (state (play ins true))

[<Fact>]
let ``入力列を変えると状態が変わる`` () =
    state (play (inputs 12345u 300) true)
    |> should not' (equal (state (play (inputs 99991u 300) true)))

// 溜まった PCM は SaveState に入らないので、比べているのはそれ以外
[<Fact>]
let ``音を取り出すかどうかで、ゲームの状態は変わらない`` () =
    let ins = inputs 12345u 300
    state (play ins true) |> should equal (state (play ins false))
