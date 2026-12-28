module FsNes.Core.Tests.Unit.Mapper.Vrc3Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Konami VRC3（mapper 73）: PRG は $8000 が 16KB 可変・$C000 が最終バンク固定、CHR は 8KB CHR-RAM。出典: NESdev VRC3

/// 各 16KB PRG バンク先頭=バンク番号マーカーの合成 VRC3 カートリッジ（8×16KB=128KB・CHR-RAM）。
let private mkCart () =
    let prg = Array.zeroCreate<byte> (8 * 0x4000)

    for b in 0..7 do
        prg.[b * 0x4000] <- byte b

    { Header =
        { Mapper = 73
          PrgBanks = 8
          ChrBanks = 0 // CHR-RAM
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = [||] // CHR-RAM 8KB
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``VRC3 PRG: $F000 で 16KB 可変 $8000 / $C000 は固定最終`` () =
    let cart = mkCart ()
    let s = Vrc3.write Vrc3.initial 0xF000us 0x03uy // bank3
    Vrc3.cpuRead s cart 0x8000us |> should equal 3uy // 可変 bank3
    Vrc3.cpuRead s cart 0xC000us |> should equal 7uy // 固定 最終 bank7

[<Fact>]
let ``VRC3 PRG: bits0-2 のみ採用（8バンク）`` () =
    let cart = mkCart ()
    let s = Vrc3.write Vrc3.initial 0xF000us 0xF9uy
    Vrc3.cpuRead s cart 0x8000us |> should equal 1uy

[<Fact>]
let ``VRC3 PRG: $8000-$D000(IRQ 領域)書込は banking を変えない`` () =
    let cart = mkCart ()

    let s =
        Vrc3.initial
        |> fun st -> Vrc3.write st 0x8000us 0x05uy
        |> fun st -> Vrc3.write st 0xC000us 0x05uy

    Vrc3.cpuRead s cart 0x8000us |> should equal 0uy // bank0 のまま

[<Fact>]
let ``VRC3: Mapper.create(73) は Vrc3 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Vrc3 _) -> ()
    | other -> failwithf "expected Vrc3, got %A" other

[<Fact>]
let ``VRC3: mirror は header 固定 / CHR-RAM リニア / work RAM 有り`` () =
    let cart = mkCart ()
    let st = Mapper.create cart |> Option.get
    Mapper.currentMirror st cart |> should equal Vertical // header 固定

    (Mapper.chrBankOffsets st cart)
    |> should equal (Array.init 8 (fun i -> i * 0x400))

    // サラマンダは $6000-$7FFF の work RAM にゲームの状態を置く
    Mapper.prgRamEnabled st |> should equal true
