module FsNes.Core.Tests.Unit.Emulator.LoadStateDeterminismTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support.PadRom

// DTO から漏れた欄は、セーブのバイト列を比べても両側で漏れて見つからない。
// 来歴の違う 2 台に同じステートを入れ、続きの画と音を比べる

/// PadRom の NMI の頭で、$2000（書き込み専用なので open bus の latch が返る）とパッドの XOR を
/// DMC の出力（$4011）と背景色（$3F00）に書く。$2007 に書いた値が latch に残って次のコマへ持ち越される。
let private openBusRom () : byte[] =
    let image = rom ()
    let nmi = 0x10 + 0x20

    let head =
        [| 0xADuy
           0x00uy
           0x20uy // LDA $2000
           0x45uy
           0x10uy // EOR $10
           0x8Duy
           0x11uy
           0x40uy // STA $4011
           0xA2uy
           0x3Fuy // LDX #$3F
           0x8Euy
           0x06uy
           0x20uy // STX $2006
           0xA2uy
           0x00uy // LDX #0
           0x8Euy
           0x06uy
           0x20uy // STX $2006
           0x8Duy
           0x07uy
           0x20uy // STA $2007
           0x8Euy
           0x06uy
           0x20uy // STX $2006（V がパレットを指したままだと、背景色でなくその番地の色が出る）
           0x8Euy
           0x06uy
           0x20uy // STX $2006
           0x4Cuy
           0x40uy
           0x80uy |] // JMP $8040（PadRom の NMI の本体）

    let body = image.[nmi .. nmi + 0x1F]
    Array.blit body 0 image (0x10 + 0x40) body.Length
    Array.blit head 0 image nmi head.Length
    image

let private boot () : IEmulator =
    match NesEmulator.LoadRomBytes(openBusRom ()) with
    | Ok e -> e :> IEmulator
    | Error err -> failwithf "load failed: %A" err

let private play (e: IEmulator) (inputs: byte[]) : unit =
    for b in inputs do
        e.SetInput(0, b)
        e.RunFrame()
        e.DrainAudio() |> ignore

/// 1 コマずつの (画, 音)
let private record (e: IEmulator) (inputs: byte[]) : (uint32[] * int16[]) list =
    [ for b in inputs do
          e.SetInput(0, b)
          e.RunFrame()
          Array.copy e.FrameBuffer, e.DrainAudio() ]

let private firstDiff (a: (uint32[] * int16[]) list) (b: (uint32[] * int16[]) list) : string option =
    List.zip a b
    |> List.indexed
    |> List.tryPick (fun (i, ((fa, sa), (fb, sb))) ->
        if fa <> fb then Some $"コマ {i} の画"
        elif sa <> sb then Some $"コマ {i} の音"
        else None)

let private before = inputs 12345u 300
let private after = inputs 777u 120

/// セーブした機械がそのまま走った続き
let private continued () =
    let e = boot ()
    play e before
    let s = (e :?> ISaveState).SaveState()
    s, record e after

[<Fact>]
let ``この試験の前提：入力が違えば、画も音も変わる`` () =
    let e1 = boot ()
    let e2 = boot ()
    let a = record e1 after
    let b = record e2 (inputs 4242u 120)
    a |> List.map fst |> should not' (equal (b |> List.map fst))
    a |> List.map snd |> should not' (equal (b |> List.map snd))

[<Fact>]
let ``別の入力で動かした機械にロードしても、セーブした機械の続きと画も音も一致する`` () =
    let s, want = continued ()

    for seed, frames in [ 99991u, 300; 31337u, 45 ] do
        let e = boot ()
        play e (inputs seed frames)
        (e :?> ISaveState).LoadState s
        e.DrainAudio() |> ignore
        firstDiff want (record e after) |> should equal None
