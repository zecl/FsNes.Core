module FsNes.Core.Tests.Unit.Mapper.Vrc1Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu

// Konami VRC1（mapper 75）。出典: NESdev VRC1

/// 各 8KB PRG バンク先頭=バンク番号マーカーの合成 VRC1 カートリッジ（PRG 16 バンク=128KB・CHR 128KB）。
let private mkCart () =
    let prg = Array.zeroCreate<byte> (16 * 0x2000)

    for b in 0..15 do
        prg.[b * 0x2000] <- byte b

    { Header =
        { Mapper = 75
          PrgBanks = 8
          ChrBanks = 16
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate<byte> (32 * 0x1000) // 32×4KB=128KB（5bit CHR 選択）
      PrgRam = Array.zeroCreate<byte> 8192 }

[<Fact>]
let ``VRC1 PRG: $8000/$A000/$C000 が 8KB 可変・$E000 が最終固定`` () =
    let cart = mkCart ()

    let s =
        Vrc1.initial
        |> fun st -> Vrc1.write st 0x8000us 0x01uy // $8000=bank1
        |> fun st -> Vrc1.write st 0xA000us 0x02uy // $A000=bank2
        |> fun st -> Vrc1.write st 0xC000us 0x03uy // $C000=bank3

    Vrc1.cpuRead s cart 0x8000us |> should equal 1uy
    Vrc1.cpuRead s cart 0xA000us |> should equal 2uy
    Vrc1.cpuRead s cart 0xC000us |> should equal 3uy
    Vrc1.cpuRead s cart 0xE000us |> should equal 15uy // 固定 最終 bank15

[<Fact>]
let ``VRC1 PRG: bits3-0 のみ採用（上位ビット無視）`` () =
    let cart = mkCart ()
    let s = Vrc1.write Vrc1.initial 0x8000us 0xF1uy
    Vrc1.cpuRead s cart 0x8000us |> should equal 1uy

[<Fact>]
let ``VRC1 PRG: 過大バンクを modulo wrap`` () =
    let cart = mkCart () // 16 バンク
    let s = Vrc1.write Vrc1.initial 0x8000us 0x0Fuy
    Vrc1.cpuRead s cart 0x8000us |> should equal 15uy

[<Fact>]
let ``VRC1 CHR: chr0=$E000 low4 + $9000 bit1 高位 / chr1=$F000 low4 + $9000 bit2 高位`` () =
    let cart = mkCart ()

    let s =
        Vrc1.initial
        |> fun st -> Vrc1.write st 0xE000us 0x05uy // chr0 low4=5
        |> fun st -> Vrc1.write st 0xF000us 0x03uy // chr1 low4=3
        |> fun st -> Vrc1.write st 0x9000us 0x06uy // .....110: M=0(V)/A=1(chr0 hi)/B=1(chr1 hi)

    let offs = Vrc1.chrBankOffsets s cart
    offs.[0] |> should equal (21 * 0x1000)
    offs.[4] |> should equal (19 * 0x1000)

[<Fact>]
let ``VRC1 CHR: $9000 の高位bit書き換えは low4 を保持する`` () =
    let cart = mkCart ()

    let s =
        Vrc1.initial
        |> fun st -> Vrc1.write st 0xE000us 0x07uy // chr0 low4=7
        |> fun st -> Vrc1.write st 0x9000us 0x02uy // A=1（chr0 hi=1）→ chr0=0x17=23
        |> fun st -> Vrc1.write st 0x9000us 0x00uy // A=0（chr0 hi=0）→ chr0=0x07=7（low4 保持）

    let offs = Vrc1.chrBankOffsets s cart
    offs.[0] |> should equal (7 * 0x1000)

[<Fact>]
let ``VRC1 mirror: $9000 bit0=0→Vertical / bit0=1→Horizontal`` () =
    let v = Vrc1.write Vrc1.initial 0x9000us 0x00uy
    Vrc1.mirror v |> should equal Vertical
    let h = Vrc1.write Vrc1.initial 0x9000us 0x01uy
    Vrc1.mirror h |> should equal Horizontal

[<Fact>]
let ``VRC1: Mapper.create(75) は Vrc1 case を返す`` () =
    match Mapper.create (mkCart ()) with
    | Some(Vrc1 _) -> ()
    | other -> failwithf "expected Vrc1, got %A" other

[<Fact>]
let ``VRC1: MapperState 経由で PRG/CHR/mirror が解決される`` () =
    let cart = mkCart ()

    let st =
        match Mapper.create cart with
        | Some(Vrc1 s) -> Vrc1(Vrc1.write s 0x8000us 0x04uy)
        | _ -> failwith "expected Vrc1"

    Mapper.cpuRead st cart 0x8000us |> should equal 4uy
    Mapper.currentMirror st cart |> should equal Vertical // 初期 $9000=0
    (Mapper.chrBankOffsets st cart).Length |> should equal 8
    Mapper.prgRamEnabled st |> should equal false
