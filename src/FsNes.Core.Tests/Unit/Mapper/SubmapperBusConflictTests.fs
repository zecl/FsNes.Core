module FsNes.Core.Tests.Unit.Mapper.SubmapperBusConflictTests

open Xunit
open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

let private RomValues = [ 0x00; 0xFF; 0x01; 0x02 ]

let private TableAt = 0x3E00

let private rom (mapper: int) (submapper: int option) : byte[] =
    let prg = Array.init (16 * 0x4000) (fun i -> byte (i / 0x4000))

    for bank in 0..15 do
        RomValues |> List.iteri (fun i v -> prg.[bank * 0x4000 + TableAt + i] <- byte v)

    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 16uy; 8uy |] 0 header 0 6
    header.[6] <- byte ((mapper &&& 0x0F) <<< 4)

    match submapper with
    | Some s ->
        header.[7] <- 0x08uy
        header.[8] <- byte (s <<< 4)
    | None -> ()

    Array.concat [ header; prg; Array.zeroCreate (8 * 0x2000) ]

let private newBus (mapper: int) (submapper: int option) : BusState =
    match INes.parse (rom mapper submapper) with
    | Error e -> failwithf "%A" e
    | Ok cart -> Bus.create cart (Mapper.create cart |> Option.get) (PpuState.create ()) (PpuBus(cart.ChrRom, Vertical))

let private written (bus: BusState) : int =
    match bus.Mapper with
    | Uxrom s -> s.PrgBank
    | Cnrom s -> s.ChrBank
    | Axrom s -> s.Bank
    | Colordreams s -> s.PrgBank ||| (s.ChrBank <<< 4)
    | m -> failwithf "%A" m

let private bankAfter (mapper: int) (submapper: int option) (value: int) (romValue: int) : int =
    let bus = newBus mapper submapper
    let at = 0xC000 + TableAt + List.findIndex ((=) romValue) RomValues
    Assert.Equal(byte romValue, (Bus.peek bus (uint16 at)))
    Bus.write bus (uint16 at) (byte value) |> ignore
    written bus

[<Theory>]
[<InlineData(2, 0x0F)>]
[<InlineData(3, 0x03)>]
[<InlineData(7, 0x07)>]
[<InlineData(11, 0x33)>]
let ``submapper 2 は書いた値と ROM の値の AND、ほかは書いた値のまま`` (mapper: int, value: int) =
    for written, romValue in [ value, 0x00; 0x00, 0xFF; value, 0x01; value, 0x02; value, 0xFF ] do
        Assert.Equal(written &&& romValue, bankAfter mapper (Some 2) written romValue)

        for submapper in [ None; Some 0; Some 1 ] do
            Assert.Equal(written, bankAfter mapper submapper written romValue)

[<Fact>]
let ``submapper 2 の UxROM は、いま $8000 に見えているバンクの値とぶつかる`` () =
    let bus = newBus 2 (Some 2)
    Bus.write bus 0xFE01us 0x05uy |> ignore
    Assert.Equal(5uy, Bus.peek bus 0x8000us)
    Bus.write bus 0x8000us 0x0Euy |> ignore
    Assert.Equal(4uy, Bus.peek bus 0x8000us)
