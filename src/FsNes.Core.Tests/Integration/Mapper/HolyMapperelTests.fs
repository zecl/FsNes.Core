module FsNes.Core.Tests.Integration.Mapper.HolyMapperelTests

open System.Text.RegularExpressions
open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support

// Holy Mapperel 0.02。マッパーの番号、PRG・WRAM・CHR の大きさ、細かい試験の結果を画面に出す。
// 期待する行は ROM の名前から作る（M<番号>_P<PRG>_C<CHR ROM> か CR<CHR RAM>_W か S<WRAM>）。

[<Literal>]
let private Suite = "holy_mapperel"

[<Literal>]
let private First = "holy_mapperel/M0_P32K_C8K_V.nes"

// 結果が出そろうのがいちばん遅いのは M28_P512K_CR32K の 402 フレーム目
[<Literal>]
let private Frames = 900

let private roms =
    [ "M0_P32K_C8K_V"
      "M0_P32K_CR32K_V"
      "M0_P32K_CR8K_V"
      "M1_P128K"
      "M1_P128K_C128K"
      "M1_P128K_C128K_S8K"
      "M1_P128K_C128K_W8K"
      "M1_P128K_C32K"
      "M1_P128K_C32K_S8K"
      "M1_P128K_C32K_W8K"
      "M1_P128K_CR8K"
      "M1_P512K_CR8K_S32K"
      "M1_P512K_CR8K_S8K"
      "M1_P512K_S32K"
      "M1_P512K_S8K"
      "M2_P128K_CR8K_V"
      "M2_P128K_V"
      "M3_P32K_C32K_H"
      "M4_P128K"
      "M4_P128K_CR32K"
      "M4_P128K_CR8K"
      "M4_P256K_C256K"
      "M7_P128K"
      "M7_P128K_CR8K"
      "M9_P128K_C64K"
      "M10_P128K_C64K_S8K"
      "M10_P128K_C64K_W8K"
      "M11_P64K_C64K_V"
      "M11_P64K_CR32K_V"
      "M28_P512K"
      "M28_P512K_CR32K"
      "M34_P128K_CR8K_H"
      "M34_P128K_H"
      "M66_P64K_C16K_V"
      "M69_P128K_C64K_S8K"
      "M69_P128K_C64K_W8K"
      "M78.3_P128K_C64K"
      "M118_P128K_C64K"
      "M180_P128K_CR8K_H"
      "M180_P128K_H" ]

let private expected (name: string) : string list =
    let size (tag: string) =
        let m = Regex.Match(name, $"_{tag}(\\d+)K")
        if m.Success then Some(int m.Groups[1].Value) else None

    let mapper = int (Regex.Match(name, "^M(\\d+)").Groups[1].Value)

    let prg = size "P" |> Option.defaultValue 0

    let wram =
        match size "[WS]" with
        | Some kb -> $"{kb}K PRG RAM OK"
        | None -> "PRG RAM MISSING"

    let chr =
        match size "C", size "CR" with
        | Some kb, _ -> $"{kb}K CHR ROM OK"
        // NROM は CHR を切り替えられないので、32 KB 積んでいても 8 KB しか見えない
        | None, Some _ when mapper = 0 -> "8K CHR RAM OK"
        | None, Some kb -> $"{kb}K CHR RAM OK"
        | None, None -> "8K CHR RAM OK"

    [ $"%03d{mapper}"; $"{prg}K PRG ROM"; wram; chr; "DETAILED TEST RESULT: 0000" ]

/// 結果の 5 行。タイルは ASCII の下 6 ビットで、英字は 0x01 から並ぶ
let private shown (machine: NesMachine) : string list =
    let bus = NesMachine.ppuBus machine

    let letter (tile: byte) =
        if tile < 0x20uy then char (tile + 0x40uy) else char tile

    [ for row in 4..8 do
          let line =
              System.String [| for col in 2..31 -> letter (bus.Read(0x2000us + uint16 (row * 32 + col))) |]

          // 1 行目は番号のあとに基板の名前が続く
          if row = 4 then line.Substring(0, 3) else line.Trim() ]

[<RomFact(First); Trait("Category", "Rom")>]
let ``Holy Mapperel の 40 本は、名前どおりのマッパーと大きさを見つけ、異常なしと出す`` () =
    let wrong =
        [ for name in roms do
              match NesEmulator.LoadRom(TestRomPaths.romPath Suite $"{name}.nes") with
              | Error e -> $"{name}: 読み込めない {e}"
              | Ok emu ->
                  let want = expected name
                  let mutable frame = 0

                  while frame < Frames && shown emu.Machine <> want do
                      (emu :> IEmulator).RunFrame()
                      frame <- frame + 1

                  if shown emu.Machine <> want then
                      let lines = shown emu.Machine |> String.concat " / "
                      $"{name}: {lines}" ]

    wrong |> should equal ([]: string list)
