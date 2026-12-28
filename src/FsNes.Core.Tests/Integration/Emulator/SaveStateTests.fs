module FsNes.Core.Tests.Integration.Emulator.SaveStateTests

open Xunit
open FsNes.Core.Emulator
open FsNes.Core.Tests.Support
open FsNes.Core.Tests.Support.BlarggPpuRunner

// マッパーの状態の取りこぼしも見えるように、IRQ を使う MMC3 の ROM で回す。

let private runOneFrame (m: NesMachine) : NesMachine =
    let target = (NesMachine.ppu m).FrameCount + 1UL
    let mutable cur = m
    let mutable steps = 0

    while (NesMachine.ppu cur).FrameCount < target && steps < 3_000_000 do
        cur <-
            match NesMachine.step cur with
            | Ok m' -> m'
            | Error e -> failwith $"step 失敗: {e}"

        steps <- steps + 1

    cur

let private advance n m =
    let mutable cur = m

    for _ in 1..n do
        cur <- runOneFrame cur

    cur

let private rom () = mmc3TestRomPath "1-clocking.nes"

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``serialize→deserialize→再serialize は冪等（全 F# record が STJ 往復）`` () =
    let path = rom ()

    match NesMachine.loadRom path with
    | Error e -> failwith $"ROM 読み込み失敗: {e}"
    | Ok m0 ->
        let m = advance 10 m0
        let bytes1 = SaveState.serialize (SaveState.toDto m)

        match SaveState.deserialize bytes1 with
        | Error e -> failwith $"deserialize 失敗: {e}"
        | Ok dto ->
            let bytes2 = SaveState.serialize dto
            Assert.Equal<byte[]>(bytes1, bytes2)

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``セーブ→進行→ロード→進行 で FrameBuffer が一致（MMC3 決定論・完全性ネット）`` () =
    let path = rom ()

    match NesMachine.loadRom path with
    | Error e -> failwith $"ROM 読み込み失敗: {e}"
    | Ok m0 ->
        let atSave = advance 90 m0
        let saved = SaveState.serialize (SaveState.toDto atSave)

        let fbA = (NesMachine.ppu (advance 40 atSave)).FrameBuffer |> Array.copy

        match NesMachine.loadRom path with
        | Error e -> failwith $"再ロード失敗: {e}"
        | Ok fresh ->
            match SaveState.deserialize saved with
            | Error e -> failwith $"deserialize 失敗: {e}"
            | Ok dto ->
                match SaveState.applyDto fresh dto with
                | Error e -> failwith $"applyDto 失敗: {e}"
                | Ok loaded ->
                    let fbB = (NesMachine.ppu (advance 40 loaded)).FrameBuffer

                    Assert.True((fbA = fbB), "セーブ/ロード後の 40 フレ後 FrameBuffer が一致しない（状態の取りこぼし）")

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``別 ROM のハッシュは applyDto で拒否される`` () =
    let path = rom ()

    match NesMachine.loadRom path with
    | Error e -> failwith $"ROM 読み込み失敗: {e}"
    | Ok m ->
        let tampered =
            { (SaveState.toDto m) with
                RomHash = "deadbeef" }

        match SaveState.applyDto m tampered with
        | Ok _ -> failwith "別 ROM ハッシュが拒否されなかった"
        | Error _ -> ()

[<Fact>]
let ``破損バイト列は deserialize で Error`` () =
    match SaveState.deserialize [| 0uy; 1uy; 2uy; 3uy |] with
    | Ok _ -> failwith "破損データが受理された"
    | Error _ -> ()

[<RomFact("mmc3_test/1-clocking.nes"); Trait("Category", "Rom")>]
let ``読み戻した PPU は、読み戻し先の機械に残っていた作業用の欄を引き継がない`` () =
    let path = rom ()

    let load () =
        match NesMachine.loadRom path with
        | Ok m -> m
        | Error e -> failwith $"ROM 読み込み失敗: {e}"

    let apply m dto =
        match SaveState.applyDto m dto with
        | Ok m' -> m'
        | Error e -> failwith $"applyDto 失敗: {e}"

    let saved = SaveState.toDto (advance 60 (load ()))

    // 巻き戻し前の機械が、行の取り込みとスプライトの評価を進めていた形
    let ahead = advance 3 (apply (load ()) saved)
    let p = NesMachine.ppu ahead
    p.BgFetchTile <- 5
    Array.fill p.BgSrcColorBit 0 p.BgSrcColorBit.Length 0x5Auy
    Array.fill p.BgSrcPal 0 p.BgSrcPal.Length 3uy
    Array.fill p.SprLine 0 p.SprLine.Length 0x7Fuy
    Array.fill p.OamIndexLo 0 p.OamIndexLo.Length 9
    p.OamCrowded <- true
    p.TintedTo <- 100

    let pa = NesMachine.ppu (apply ahead saved)
    let pf = NesMachine.ppu (apply (load ()) saved)

    Assert.Equal(pf.BgFetchTile, pa.BgFetchTile)
    Assert.Equal<byte[]>(pf.BgSrcColorBit, pa.BgSrcColorBit)
    Assert.Equal<byte[]>(pf.BgSrcPal, pa.BgSrcPal)
    Assert.Equal<byte[]>(pf.SprLine, pa.SprLine)
    Assert.Equal<int[]>(pf.OamIndexLo, pa.OamIndexLo)
    Assert.Equal(pf.OamCrowded, pa.OamCrowded)
    Assert.Equal(pf.TintedTo, pa.TintedTo)
