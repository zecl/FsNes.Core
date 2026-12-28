module FsNes.Core.Tests.Unit.Mapper.Mapper118Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// mapper 118（TxSROM）: banking と IRQ は MMC3 と同じで、CHR バンクの bit7 がネームテーブルを選ぶ。$A000 のミラーは使わない。
// CHR mode 0 は R0→slot 0,1 と R1→slot 2,3、mode 1 は R2-R5→slot 0-3。出典: NESdev INES_Mapper_118

/// ntSources の符号化: CIRAM の bank b は -(b+1)
let private ciram b = -(b + 1)

let private mkState (bankSelect: byte) (banks: byte[]) : Mapper4.State =
    { Mapper4.initial with
        BankSelect = bankSelect
        Banks = banks }

[<Fact>]
let ``ntSources: CHR mode0 は R0 bit7→slot0,1 / R1 bit7→slot2,3`` () =
    let s = mkState 0x00uy [| 0x80uy; 0x00uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
    Mapper118.ntSources s |> should equal [| ciram 1; ciram 1; ciram 0; ciram 0 |] // [-2;-2;-1;-1]

[<Fact>]
let ``ntSources: CHR mode1 は R2-R5 bit7→slot0-3 個別`` () =
    let s = mkState 0x80uy [| 0uy; 0uy; 0x80uy; 0x00uy; 0x80uy; 0x00uy; 0uy; 0uy |]
    Mapper118.ntSources s |> should equal [| ciram 1; ciram 0; ciram 1; ciram 0 |] // [-2;-1;-2;-1]

[<Fact>]
let ``ntSources: mode0 で R2-R5 の bit7 は NT に効かない（mode で駆動 register が入替）`` () =
    let s = mkState 0x00uy [| 0uy; 0uy; 0x80uy; 0x80uy; 0x80uy; 0x80uy; 0uy; 0uy |]
    Mapper118.ntSources s |> should equal [| ciram 0; ciram 0; ciram 0; ciram 0 |]

[<Fact>]
let ``ntSources: mode1 で R0/R1 の bit7 は NT に効かない`` () =
    let s = mkState 0x80uy [| 0x80uy; 0x80uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
    Mapper118.ntSources s |> should equal [| ciram 0; ciram 0; ciram 0; ciram 0 |]

[<Theory>]
[<InlineData(0x00, 0)>]
[<InlineData(0x80, 1)>]
[<InlineData(0x7F, 0)>]
[<InlineData(0xFF, 1)>]
let ``ntSources: bit7 のみが NT を決める（下位ビットは無視）`` (r0: int) (nt: int) =
    let s = mkState 0x00uy [| byte r0; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
    (Mapper118.ntSources s).[0] |> should equal (ciram nt)

let private mkCart () =
    { Header =
        { Mapper = 118
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.init (8 * 0x4000) (fun i -> byte (i / 0x2000)) // 各 8KB=番号
      ChrRom = Array.init (16 * 0x2000) (fun i -> byte (i / 0x400)) // 各 1KB=番号
      PrgRam = Array.zeroCreate<byte> 0x2000 }

[<Fact>]
let ``Mapper: mapper 118 は TxSRom として生成される`` () =
    match Mapper.create (mkCart ()) with
    | Some(TxSRom _) -> ()
    | other -> failwithf "mapper 118 が TxSRom に解決されない: %A" other

[<Fact>]
let ``Mapper: banking は Mapper4(MMC3) に委譲される（PRG/CHR とも MMC3 と同一）`` () =
    let cart = mkCart ()
    let stTx = Mapper.cpuWrite (Mapper.create cart).Value cart 0x8000us 0x06uy
    let stTx2 = Mapper.cpuWrite stTx cart 0x8001us 0x03uy

    let s4 =
        Mapper4.write (Mapper4.write Mapper4.initial 0x8000us 0x06uy) 0x8001us 0x03uy

    Mapper.cpuRead stTx2 cart 0x8000us
    |> should equal (Mapper4.cpuRead s4 cart 0x8000us)

[<Fact>]
let ``Mapper: PRG-RAM を持つ（MMC3 同型）`` () =
    Mapper.prgRamEnabled (Mapper.create (mkCart ())).Value |> should equal true

[<Fact>]
let ``Mapper: currentMirror は header 既定（NT は SetNtSources 経路ゆえ非経路）`` () =
    let cart = mkCart ()
    Mapper.currentMirror (Mapper.create cart).Value cart |> should equal Vertical
