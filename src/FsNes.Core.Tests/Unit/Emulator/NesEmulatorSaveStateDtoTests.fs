module FsNes.Core.Tests.Unit.Emulator.NesEmulatorSaveStateDtoTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Emulator
open FsNes.Core.Emulator.SaveStateDto

/// 16KB PRG + 8KB CHR の最小の NROM iNES（全部 0・vertical mirroring）
let private minimalNromInes () : byte[] =
    let header =
        [| 0x4Euy
           0x45uy
           0x53uy
           0x1Auy // "NES\x1A"
           0x01uy // 16KB PRG
           0x01uy // 8KB CHR
           0x01uy // flags6: vertical mirroring・Mapper 0
           0x00uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy
           0uy |]

    Array.append header (Array.zeroCreate<byte> (16 * 1024 + 8 * 1024))

let private freshEmu () : NesEmulator =
    match NesEmulator.LoadRomBytes(minimalNromInes ()) with
    | Error e -> failwithf "合成 iNES のロードに失敗: %A" e
    | Ok emu -> emu

[<Fact>]
let ``SaveStateDto は現在状態を DTO で返す（直列化しない）`` () =
    let emu = freshEmu ()
    let dto = emu.SaveStateDto()
    dto.FormatVersion |> should equal SaveStateDto.FormatVersion
    dto.RomHash |> should not' (equal "")

[<Fact>]
let ``LoadStateDto → SaveStateDto は注入した非自明値を往復する`` () =
    let emu = freshEmu ()
    let baseDto = emu.SaveStateDto()

    // RomHash と lengths は残し、CPU のレジスタだけを変える
    let richDto =
        { baseDto with
            Cpu =
                { baseDto.Cpu with
                    A = 0x11uy
                    X = 0x22uy
                    Y = 0x33uy
                    SP = 0x44uy
                    PC = 0xC5A0us } }

    emu.LoadStateDto(richDto)
    let outDto = emu.SaveStateDto()

    outDto.Cpu.A |> should equal 0x11uy
    outDto.Cpu.X |> should equal 0x22uy
    outDto.Cpu.Y |> should equal 0x33uy
    outDto.Cpu.SP |> should equal 0x44uy
    outDto.Cpu.PC |> should equal 0xC5A0us

[<Fact>]
let ``LoadStateDto は別 ROM（RomHash 不一致）を例外で弾く`` () =
    let emu = freshEmu ()
    let dto = emu.SaveStateDto()
    let wrong = { dto with RomHash = "deadbeef" }
    (fun () -> emu.LoadStateDto(wrong)) |> should throw typeof<System.Exception>

let private chrRamEmu () : NesEmulator =
    let rom = minimalNromInes ()
    // CHR のバンク数 0 は CHR-RAM 8KB
    let ines = Array.append (Array.sub rom 0 16) (Array.zeroCreate<byte> (16 * 1024))
    ines.[5] <- 0uy

    match NesEmulator.LoadRomBytes ines with
    | Error e -> failwithf "合成 iNES のロードに失敗: %A" e
    | Ok emu -> emu

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``SaveStateDtoReusing は SaveStateDto と同じ中身を、前の DTO の大きい配列へ上書きして返す`` (chrRam: bool) =
    let emu = if chrRam then chrRamEmu () else freshEmu ()
    let ie = emu :> FsNes.Core.IEmulator
    ie.RunFrame()
    let prev = emu.SaveStateDto()

    // 前の DTO と違う中身にする。上書きし損ねると、前の値が残る
    let ram = NesMachine.ram emu.Machine
    ram.[0x0123] <- 0xABuy
    ie.RunFrame()

    let fresh = emu.SaveStateDto()
    let reused = emu.SaveStateDtoReusing prev

    reused |> should equal fresh
    reused.Ram.[0x0123] |> should equal fresh.Ram.[0x0123]
    obj.ReferenceEquals(reused.Ram, prev.Ram) |> should equal true
    obj.ReferenceEquals(reused.Vram, prev.Vram) |> should equal true
    obj.ReferenceEquals(reused.Settled, prev.Settled) |> should equal true
    obj.ReferenceEquals(reused.Ppu.Oam, prev.Ppu.Oam) |> should equal true

    if chrRam then
        reused.ChrRam.Length |> should equal 0x2000
        obj.ReferenceEquals(reused.ChrRam, prev.ChrRam) |> should equal true

[<Fact>]
let ``使い回した DTO を入れると、その時の状態へ戻る`` () =
    let emu = freshEmu ()
    let ie = emu :> FsNes.Core.IEmulator
    let mutable slot = emu.SaveStateDto()

    for _ in 1..3 do
        ie.RunFrame()
        slot <- emu.SaveStateDtoReusing slot

    let kept = emu.SaveStateDto()

    for _ in 1..5 do
        ie.RunFrame()

    emu.LoadStateDto slot
    emu.SaveStateDto() |> should equal kept
