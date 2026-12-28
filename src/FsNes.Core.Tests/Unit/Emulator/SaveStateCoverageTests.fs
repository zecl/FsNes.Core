module FsNes.Core.Tests.Unit.Emulator.SaveStateCoverageTests

open Xunit
open FsUnit.Xunit
open Microsoft.FSharp.Reflection
open FsNes.Core.Ppu
open FsNes.Core.Emulator.SaveStateDto

let private fieldNames (t: System.Type) : Set<string> =
    FSharpType.GetRecordFields t |> Array.map (fun p -> p.Name) |> set

// PpuState に欄を足したら、PpuDto に載せるか、ここに理由ごと足す
let private ppuNotSaved =
    Map
        [ "FrameBuffer", "画。次のコマで描き直す"
          "BgSrcColorBit", "1 行の途中の取り込み。行の終わりで使い切る"
          "BgSrcPal", "1 行の途中の取り込み。行の終わりで使い切る"
          "BgPalBuf", "1 行の途中の取り込み。行の頭で読み直す"
          "TintLine", "1 行の途中の取り込み。行の終わりで使い切る"
          "TintedTo", "1 行の途中の取り込み。行の終わりで 0 に戻る"
          "BackdropLine", "1 行の途中の取り込み。行の終わりで使い切る"
          "BackdropTo", "1 行の途中の取り込み。行の終わりで 0 に戻る"
          "BgFetchTile", "1 行の途中の取り込み。行の終わりで -1 に戻る"
          "BgFetchV", "SaveState の一番上に載せている。古いセーブは 0 で読む"
          "BgHeld", "SaveState の一番上に載せている。古いセーブは 0 で読む"
          "SprHeld", "SaveState の一番上に載せている。古いセーブは 0 で読む"
          "SprLine", "1 行の途中の取り込み。行の終わりで使い切る"
          "SprClaims", "1 行の中の重なりの控え。行ごとに番号を変えて使い捨てる"
          "OamIndexLo", "スプライトの索引。OAM から作り直す"
          "OamIndexHi", "スプライトの索引。OAM から作り直す"
          "OamIndexFor", "スプライトの索引。OAM から作り直す"
          "OpenBusAge", "SaveState の一番上に載せている。古いセーブは 0 で読む"
          "OamCrowded", "スプライトの索引。OAM から作り直す"
          "OamNearby", "スプライトの索引。OAM から作り直す"
          "SpriteSlots", "1 行の途中の取り込み。行ごとに選び直す"
          "OamSeen", "OAM を前と比べたかの印。読み込んだら比べ直す" ]

[<Fact>]
let ``PpuState の欄は、PpuDto に載っているか、載せない理由がある`` () =
    let state = fieldNames typeof<PpuState>
    let dto = fieldNames typeof<PpuDto>
    let skipped = ppuNotSaved |> Map.keys |> set

    Set.difference state (Set.union dto skipped) |> should be Empty
    Set.intersect dto skipped |> should be Empty
    Set.difference skipped state |> should be Empty
