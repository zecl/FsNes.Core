module FsNes.Core.Tests.Integration.Mapper.Mapper31BusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus

let private mkCart (prgKb: int) =
    { Header =
        { Mapper = 31
          PrgBanks = prgKb / 16
          ChrBanks = 0
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (prgKb * 1024) (fun i -> byte (i / 0x1000))
      ChrRom = Array.zeroCreate<byte> 0
      PrgRam = Array.zeroCreate<byte> 0 }

let private mkBus (cart: Cartridge) =
    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus(cart.ChrRom, cart.Header.Mirror)
    Bus.create cart mapper ppu ppuBus

let private readAt bus (addr: uint16) = snd (Bus.read bus addr)

[<Fact>]
let ``Mapper.create(31) は InlNsf を返す`` () =
    match Mapper.create (mkCart 64) with
    | Some(InlNsf _) -> ()
    | other -> failwithf "expected InlNsf, got %A" other

[<Fact>]
let ``Bus(31): 電源投入時の $F000 は最後の 4 KB`` () =
    readAt (mkBus (mkCart 64)) 0xF000us |> should equal 15uy

[<Fact>]
let ``Bus(31): $5FF8-$5FFF は $8000 から 4 KB ずつの窓を選ぶ`` () =
    let bus =
        [ 0..7 ]
        |> List.fold (fun b i -> Bus.write b (0x5FF8us + uint16 i) (byte (i + 3))) (mkBus (mkCart 64))

    [ 0..7 ]
    |> List.map (fun i -> readAt bus (0x8000us + uint16 (i * 0x1000)))
    |> should equal [ 3uy .. 10uy ]

[<Fact>]
let ``Bus(31): $5000-$5FF7 の書き込みも下 3 ビットのレジスタに届く`` () =
    let bus = Bus.write (mkBus (mkCart 64)) 0x5002us 9uy
    let bus = Bus.write bus 0x5A17us 4uy
    readAt bus 0xA000us |> should equal 9uy
    readAt bus 0xF000us |> should equal 4uy

[<Fact>]
let ``Bus(31): バンク番号は ROM の大きさで折り返す`` () =
    readAt (Bus.write (mkBus (mkCart 16)) 0x5FF8us 0xFEuy) 0x8000us
    |> should equal 2uy
