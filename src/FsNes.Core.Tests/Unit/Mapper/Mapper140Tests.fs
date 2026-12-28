module FsNes.Core.Tests.Unit.Mapper.Mapper140Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// JALECO-JF-11 / JF-14（iNES mapper 140・ミシシッピー殺人事件）。GNROM（66）と同じ窓で、
// レジスタが $6000-$7FFF にある。[..PP CCCC]: P = PRG 32KB、C = CHR 8KB。出典: NESdev INES_Mapper_140。

/// PRG 128KB（32KB x4・各先頭=バンク番号）+ CHR 128KB（8KB x16・各先頭=バンク番号）。
let private mkCart () =
    { Header =
        { Mapper = 140
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (4 * 0x8000) (fun i -> if i % 0x8000 = 0 then byte (i / 0x8000) else 0uy)
      ChrRom = Array.zeroCreate (16 * 0x2000)
      PrgRam = Array.zeroCreate 0x2000 }

let private create () = (Mapper.create (mkCart ())).Value

let private write6000 st (addr: uint16) value =
    match Mapper.applyRegBand6000Write st addr value with
    | ValueSome s -> s
    | ValueNone -> failwith "140 が $6000-$7FFF のレジスタを受けない"

[<Fact>]
let ``mapper 140 は JalecoJf11 として生成される`` () =
    match create () with
    | JalecoJf11 _ -> ()
    | other -> failwithf "mapper 140 が JalecoJf11 に解決されない: %A" other

[<Fact>]
let ``$6000-$7FFF の bit4-5 が PRG 32KB、bit0-3 が CHR 8KB`` () =
    let cart = mkCart ()
    let st = write6000 (create ()) 0x7FFFus 0x2Buy
    Mapper.cpuRead st cart 0x8000us |> should equal 2uy
    Mapper.chrBankOffsets st cart |> Array.head |> should equal (11 * 0x2000)

[<Fact>]
let ``$8000-$FFFF への書き込みではバンクが変わらない`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 0x2Buy
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy

[<Fact>]
let ``save state を往復してもバンクが残る`` () =
    let cart = mkCart ()
    let st = write6000 (create ()) 0x6000us 0x37uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded -> NesMachine.mapper loaded |> should equal st
