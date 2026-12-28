module FsNes.Core.Tests.Unit.Ppu.PpuRegistersTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private mkBus () = PpuBus([||], Horizontal)

[<Fact>]
let ``readStatusAt は VBlank フラグをクリアする`` () =
    let state =
        { (PpuState.create ()) with
            Status = PpuState.VBlankFlag }

    let result = PpuRegisters.readStatusAt state
    result.State.Status &&& PpuState.VBlankFlag |> should equal 0uy

[<Fact>]
let ``readStatusAt は現在の status byte を返す`` () =
    // 下 5 bit には open bus の値が混ざるが、ここでは 0
    let state =
        { (PpuState.create ()) with
            Status = 0xE0uy }

    let result = PpuRegisters.readStatusAt state
    result.Data |> should equal 0xE0uy

[<Fact>]
let ``readStatusAt は w latch をリセットする`` () =
    let state = { (PpuState.create ()) with W = true }
    let result = PpuRegisters.readStatusAt state
    result.State.W |> should equal false

[<Fact>]
let ``writePpuAddr は 1 回目の書き込みで t の上位 6 bit を設定する`` () =
    let state = PpuRegisters.writePpuAddr (PpuState.create ()) 0x21uy
    // t = (0x21 & 0x3F) << 8
    state.T |> should equal 0x2100us
    state.W |> should equal true

[<Fact>]
let ``writePpuAddr は 2 回目の書き込みでアドレスを完成させ v にラッチする`` () =
    let state1 = PpuRegisters.writePpuAddr (PpuState.create ()) 0x21uy
    let state2 = PpuRegisters.writePpuAddr state1 0x05uy
    state2.V |> should equal 0x2105us
    state2.T |> should equal 0x2105us
    state2.W |> should equal false

[<Fact>]
let ``writePpuAddr は 1 回目の書き込みで t の bit 14 をクリアする`` () =
    let state = PpuRegisters.writePpuAddr (PpuState.create ()) 0x7Fuy
    // 0x7F & 0x3F = 0x3F
    state.T |> should equal 0x3F00us

[<Fact>]
let ``writePpuData は V を 1 インクリメントする（PPUCTRL bit2 = 0）`` () =
    let bus = mkBus ()

    let state =
        { (PpuState.create ()) with
            V = 0x2000us }

    let state' = PpuRegisters.writePpuData state bus 0x42uy
    state'.V |> should equal 0x2001us

[<Fact>]
let ``writePpuData は V を 32 インクリメントする（PPUCTRL bit2 = 1）`` () =
    let bus = mkBus ()

    let state =
        { (PpuState.create ()) with
            V = 0x2000us
            Ctrl = PpuState.VramIncStep }

    let state' = PpuRegisters.writePpuData state bus 0x42uy
    state'.V |> should equal 0x2020us

// CHR-RAM のゲーム（Battletoads など）はタイルをここから送る。残らないと絵が全部 0 になり、スプライト 0 の当たりを待って止まる
[<Fact>]
let ``writePpuData は CHR-RAM への書き込みを保持し読み戻せる（isChrRam）`` () =
    let bus = mkBus () // CHR が空なら CHR-RAM

    let state =
        { (PpuState.create ()) with
            V = 0x0000us }

    let state' = PpuRegisters.writePpuData state bus 0xABuy
    bus.Read(0x0000us) |> should equal 0xABuy
    // $2007 からも、1 回遅れで読み戻せる
    let _, s1 = PpuRegisters.readPpuData state' bus // 1 回読み捨てる
    // 6 ドット以内に続けて読むと PPU が無視するので、read ごとに時刻を進める
    let state2 =
        { s1 with
            V = 0x0000us
            Cycle = s1.Cycle + 6 }

    let _, s2 = PpuRegisters.readPpuData state2 bus // バッファ充填
    s2.Cycle <- s2.Cycle + 6
    let data, _ = PpuRegisters.readPpuData s2 bus
    data |> should equal 0xABuy

// CHR-RAM のゲームを CHR-ROM と取り違えると、書き込みが黙って捨てられ、絵が 0 のままになる
[<Fact>]
let ``writePpuData は CHR-ROM では破棄される（not isChrRam）`` () =
    let bus = PpuBus(Array.zeroCreate<byte> 8192, Horizontal) // CHR があれば CHR-ROM

    let state =
        { (PpuState.create ()) with
            V = 0x0000us }

    PpuRegisters.writePpuData state bus 0xABuy |> ignore
    bus.Read(0x0000us) |> should equal 0x00uy

[<Fact>]
let ``readPpuData は非パレットアドレスでバッファ値を返す`` () =
    let bus = mkBus ()
    bus.Write(0x2000us, 0xABuy)
    // 1 回目は前のバッファの値（0x00）を返し、0xAB がバッファに入る
    let state =
        { (PpuState.create ()) with
            V = 0x2000us }

    let data1, state1 = PpuRegisters.readPpuData state bus
    data1 |> should equal 0x00uy // 旧バッファ（初期値）
    // 2 回目は 0xAB が返る（6 ドット以内だと無視されるので時刻を進める）
    state1.Cycle <- state1.Cycle + 6
    let data2, _ = PpuRegisters.readPpuData state1 bus
    data2 |> should equal 0xABuy

[<Fact>]
let ``writeCtrl は t の nametable select bit を設定する`` () =
    // 下 2 bit が t の bit 11-10 に入る
    let state = PpuRegisters.writeCtrl (PpuState.create ()) 0x03uy // NT = 3
    state.T &&& 0x0C00us |> should equal 0x0C00us

[<Fact>]
let ``writeScroll は 1 回目の書き込みで coarse X と fine X を設定する`` () =
    // 0x95 = 10010_101 → coarse X = 18、fine X = 5
    let state = PpuRegisters.writeScroll (PpuState.create ()) 0x95uy
    state.T &&& 0x001Fus |> should equal 0x0012us // coarse X = 18
    state.X |> should equal 0x05uy // fine X = 5
    state.W |> should equal true

[<Fact>]
let ``writeScroll は 2 回目の書き込みで coarse Y と fine Y を設定する`` () =
    // 0xCE = 11001_110 → coarse Y = 25（t[9:5]）、fine Y = 6（t[14:12]）
    let state1 = PpuRegisters.writeScroll (PpuState.create ()) 0x00uy // 1 回目（X）
    let state2 = PpuRegisters.writeScroll state1 0xCEuy // 2 回目（Y）
    state2.T &&& 0x03E0us |> should equal 0x0320us
    state2.T &&& 0x7000us |> should equal 0x6000us
    state2.W |> should equal false

[<Fact>]
let ``readPpuData はパレットアドレスで現在値を即座に返す`` () =
    let bus = mkBus ()
    bus.Write(0x3F01us, 0x1Duy)

    let state =
        { (PpuState.create ()) with
            V = 0x3F01us }

    let data, _ = PpuRegisters.readPpuData state bus
    data |> should equal 0x1Duy

[<Fact>]
let ``readPpuData はパレット読みで read buffer に下敷きの NT VRAM を入れる`` () =
    // 出典: blargg vram_access の 6 番。$3Fxx の下には $2Fxx のネームテーブルがある
    let bus = mkBus ()
    bus.Write(0x2F01us, 0x42uy) // 下敷きの NT VRAM
    bus.Write(0x3F01us, 0x1Duy) // パレット

    let state =
        { (PpuState.create ()) with
            V = 0x3F01us
            ReadBuf = 0x99uy }

    let data, state' = PpuRegisters.readPpuData state bus
    data |> should equal 0x1Duy
    state'.ReadBuf |> should equal 0x42uy // 下にあるネームテーブルの値

[<Fact>]
let ``readPpuData は非パレット読みで buffer を実アドレス値で更新する`` () =
    let bus = mkBus ()
    bus.Write(0x2100us, 0x37uy)

    let state =
        { (PpuState.create ()) with
            V = 0x2100us
            ReadBuf = 0x00uy }

    let data, state' = PpuRegisters.readPpuData state bus
    data |> should equal 0x00uy // 前のバッファの値
    state'.ReadBuf |> should equal 0x37uy

// $2005 と $2006 は、1 回目か 2 回目かを覚える旗 w を共有し、$2002 を読むと 1 回目に戻る

[<Fact>]
let ``w トグルは 2005 と 2006 で共有＝2005 の後の 2006 は 2 回目書き込み扱い`` () =
    let s1 = PpuRegisters.writeScroll (PpuState.create ()) 0x00uy // W→true
    let s2 = PpuRegisters.writePpuAddr s1 0x21uy // W=true → 2 回目経路
    // 1 回目の扱いなら t=0x2100 になる
    s2.T |> should equal 0x0021us
    s2.V |> should equal 0x0021us
    s2.W |> should equal false

[<Fact>]
let ``w トグル共有: 2006 の後の 2005 は 2 回目（Y）経路になる`` () =
    let s1 = PpuRegisters.writePpuAddr (PpuState.create ()) 0x21uy // W→true・t=0x2100
    let s2 = PpuRegisters.writeScroll s1 0xCEuy // W=true → Y 経路
    // t = (fineY 6<<12) | (coarseY 25<<5)
    s2.T |> should equal 0x6320us
    s2.W |> should equal false

[<Fact>]
let ``2002 読みは共有 w トグルをリセットする（途中シーケンスを 1 回目へ戻す）`` () =
    let s1 = PpuRegisters.writeScroll (PpuState.create ()) 0x00uy // W→true
    let s2 = (PpuRegisters.readStatusAt s1).State // W→false（リセット）
    let s3 = PpuRegisters.writePpuAddr s2 0x21uy // W=false → 1 回目経路
    s3.T |> should equal 0x2100us // 1 回目の扱い
    s3.W |> should equal true

[<Fact>]
let ``loopy T フル組み立て: 2000 NT + 2005 X + 2005 Y が全フィールド保存で合成される`` () =
    let s0 = PpuRegisters.writeCtrl (PpuState.create ()) 0x02uy // NT=2 → t[11:10]=0b10
    let s1 = PpuRegisters.writeScroll s0 0x3Duy // X: coarseX=0x3D>>3=7・fineX=5・W→true
    let s2 = PpuRegisters.writeScroll s1 0xCEuy // Y: coarseY=25・fineY=6・W→false
    // t = NT(0x0800) | coarseX(7) | coarseY(25<<5=0x320) | fineY(6<<12=0x6000)
    s2.T |> should equal 0x6B27us
    s2.X |> should equal 0x05uy // fine X は別レジスタで保持
    s2.T &&& 0x001Fus |> should equal 0x0007us // coarse X = 7
    s2.T &&& 0x0C00us |> should equal 0x0800us // NT = 2
    s2.T &&& 0x03E0us |> should equal 0x0320us // coarse Y = 25
    s2.T &&& 0x7000us |> should equal 0x6000us // fine Y = 6

[<Fact>]
let ``writeCtrl は NT 以外の t フィールドを保存する`` () =
    let s1 = PpuRegisters.writeScroll (PpuState.create ()) 0x3Duy // coarseX=7
    let s2 = PpuRegisters.writeCtrl s1 0x02uy // NT=2
    s2.T &&& 0x001Fus |> should equal 0x0007us // coarse X はそのまま
    s2.T &&& 0x0C00us |> should equal 0x0800us // NT = 2

[<Fact>]
let ``writeOamData は attribute byte の bit 2-4 をマスクする`` () =
    // OamAddr を 4 で割った余りが 2 なら属性
    let state =
        { PpuState.create () with
            OamAddr = 0x02uy }

    let state' = PpuRegisters.writeOamData state 0xFFuy
    state'.Oam.[0x02] |> should equal 0xE3uy

[<Fact>]
let ``writeOamData は非 attribute byte をマスクしない`` () =
    // 余り 0・1・3 は Y・タイル・X
    let state =
        { PpuState.create () with
            OamAddr = 0x00uy }

    let state' = PpuRegisters.writeOamData state 0xFFuy
    state'.Oam.[0x00] |> should equal 0xFFuy

[<Fact>]
let ``writeOamData は全 sprite entry の attribute byte をマスクする`` () =
    // 0x06 は 2 体目の属性
    let state =
        { PpuState.create () with
            OamAddr = 0x06uy }

    let state' = PpuRegisters.writeOamData state 0xFFuy
    state'.Oam.[0x06] |> should equal 0xE3uy

[<Fact>]
let ``writeOamData は OamAddr をインクリメントする`` () =
    let state =
        { PpuState.create () with
            OamAddr = 0x10uy }

    let state' = PpuRegisters.writeOamData state 0x42uy
    state'.OamAddr |> should equal 0x11uy
