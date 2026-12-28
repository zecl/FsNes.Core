module FsNes.Core.Tests.Unit.Bus.BusTapTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private mkState () =
    let cart =
        { Header =
            { Mapper = 0
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = Array.init 0x8000 (fun i -> byte i)
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    Bus.create cart Nrom (PpuState.create ()) (PpuBus([||], Horizontal))

let private recordWith (state: BusState) (marks: byte[]) =
    let seen = ResizeArray<BusAccess * uint16 * byte * byte>()
    state.Tap.Set(marks, fun k a v o -> seen.Add((k, a, v, o)))
    seen

// すべての番地で読みと書きを知らせる
let private record (state: BusState) =
    recordWith state (Array.create 65536 3uy)

[<Fact>]
let ``立てていなければ何も知らせない`` () =
    let state = mkState ()
    let seen = record state
    state.Tap.Clear()

    Bus.write state 0x0010us 5uy |> ignore
    Bus.readValue state 0x0010us |> ignore

    seen.Count |> should equal 0

[<Fact>]
let ``印の無い番地は知らせず、読みだけの印なら書きを知らせない`` () =
    let state = mkState ()
    let marks = Array.zeroCreate 65536
    marks.[0x0010] <- 1uy
    let seen = recordWith state marks

    Bus.write state 0x0011us 5uy |> ignore
    Bus.readValue state 0x0011us |> ignore
    Bus.write state 0x0010us 5uy |> ignore
    Bus.readValue state 0x0010us |> ignore

    List.ofSeq seen |> should equal [ (Read, 0x0010us, 5uy, 5uy) ]

[<Fact>]
let ``書きは書く直前の値と一緒に知らせる`` () =
    let state = mkState ()
    Bus.write state 0x0010us 4uy |> ignore
    let seen = record state

    Bus.write state 0x0010us 5uy |> ignore

    List.ofSeq seen |> should equal [ (Write, 0x0010us, 5uy, 4uy) ]
    Bus.peek state 0x0010us |> should equal 5uy

[<Fact>]
let ``同じ値の書き込みも知らせる`` () =
    let state = mkState ()
    Bus.write state 0x0010us 5uy |> ignore
    let seen = record state

    Bus.write state 0x0010us 5uy |> ignore

    List.ofSeq seen |> should equal [ (Write, 0x0010us, 5uy, 5uy) ]

[<Fact>]
let ``読みは読んだ値を知らせる`` () =
    let state = mkState ()
    let seen = record state

    Bus.readValue state 0x8003us |> ignore

    List.ofSeq seen |> should equal [ (Read, 0x8003us, 3uy, 3uy) ]

[<Fact>]
let ``PPU と APU のレジスタへの書き込みも知らせる`` () =
    let state = mkState ()
    let seen = record state

    Bus.write state 0x2000us 0x80uy |> ignore
    Bus.write state 0x4015us 0x0Fuy |> ignore

    seen
    |> Seq.map (fun (k, a, v, _) -> k, a, v)
    |> List.ofSeq
    |> should equal [ (Write, 0x2000us, 0x80uy); (Write, 0x4015us, 0x0Fuy) ]

[<Fact>]
let ``OAM DMA の読みは知らせない`` () =
    let state = mkState ()
    let seen = record state

    Bus.write state 0x4014us 0x02uy |> ignore

    seen
    |> Seq.map (fun (k, a, v, _) -> k, a, v)
    |> List.ofSeq
    |> should equal [ (Write, 0x4014us, 0x02uy) ]

[<Fact>]
let ``数えていなければ回数の配列も作らない`` () =
    let state = mkState ()
    Bus.readValue state 0x0342us |> ignore
    state.Tap.Active |> should equal false
    state.Tap.Reads.Length |> should equal 0

[<Fact>]
let ``数えると番地ごとの読み書きが入り、RAM のミラーは $0000-$07FF に畳む`` () =
    let state = mkState ()
    state.Tap.Counting <- true
    Bus.readValue state 0x0342us |> ignore
    Bus.readValue state 0x0B42us |> ignore
    Bus.write state 0x1342us 1uy |> ignore
    Bus.write state 0x6000us 2uy |> ignore
    state.Tap.Reads.[0x0342] |> should equal 2
    state.Tap.Reads.[0x0B42] |> should equal 0
    state.Tap.Writes.[0x0342] |> should equal 1
    state.Tap.Writes.[0x6000] |> should equal 1

[<Fact>]
let ``ウォッチと数えるのは一緒に効き、ウォッチを外しても数え続ける`` () =
    let state = mkState ()
    state.Tap.Counting <- true
    let marks = Array.zeroCreate<byte> 65536
    marks.[0x0300] <- 1uy
    let seen = recordWith state marks
    Bus.readValue state 0x0300us |> ignore
    Bus.readValue state 0x0301us |> ignore
    seen.Count |> should equal 1
    state.Tap.Clear()
    Bus.readValue state 0x0300us |> ignore
    seen.Count |> should equal 1
    state.Tap.Active |> should equal true
    state.Tap.Reads.[0x0300] |> should equal 2
    state.Tap.Reads.[0x0301] |> should equal 1

[<Fact>]
let ``ResetCounts で 0 に戻り、数えるのを止めると増えない`` () =
    let state = mkState ()
    state.Tap.Counting <- true
    Bus.readValue state 0x0342us |> ignore
    state.Tap.ResetCounts()
    state.Tap.Reads.[0x0342] |> should equal 0
    state.Tap.Counting <- false
    state.Tap.Active |> should equal false
    Bus.readValue state 0x0342us |> ignore
    state.Tap.Reads.[0x0342] |> should equal 0

[<Fact>]
let ``数えるのを止めても、ウォッチが張ってあれば知らせ続ける`` () =
    let state = mkState ()
    state.Tap.Counting <- true
    let marks = Array.zeroCreate<byte> 65536
    marks.[0x0300] <- 1uy
    let seen = recordWith state marks
    state.Tap.Counting <- false
    Bus.readValue state 0x0300us |> ignore
    seen.Count |> should equal 1
