module FsNes.Core.Tests.Unit.Mapper.Mmc2LatchWiringTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// 標準の MMC2 検証 ROM が無いので、PpuBus.Read からラッチの切り替えまでの配線を合成の CHR で確かめる

let private chrLen = 128 * 1024

/// 各 4KB CHR バンクの先頭バイト = バンク番号のマーカー CHR-ROM（128KB=32バンク）。
let private mkChr () =
    let chr = Array.zeroCreate<byte> chrLen

    for bank in 0 .. (chrLen / 0x1000) - 1 do
        chr.[bank * 0x1000] <- byte bank

    chr

/// Bus.create の MMC2 / MMC4 の配線をまねた PpuBus とラッチ
let private wire () =
    let unit = Mmc2LatchUnit()
    let bus = PpuBus(mkChr (), Vertical)
    bus.SetChrBanks(unit.ChrBankOffsets chrLen)

    bus.OnChrFetched <-
        (fun addr ->
            if unit.ApplyFetch addr then
                bus.SetChrBanks(unit.ChrBankOffsets chrLen))

    bus, unit

[<Fact>]
let ``PpuBus.Read: 窓0 トリガ $0FE8 の次 read で CHR バンクが FD→FE へ flip`` () =
    let bus, unit = wire ()
    unit.ApplyChrWrite(0xB000us, 1uy) // Bank0FD=1
    unit.ApplyChrWrite(0xC000us, 6uy) // Bank0FE=6
    bus.SetChrBanks(unit.ChrBankOffsets chrLen) // レジスタ設定を反映（初期 Latch0=FD）

    bus.Read 0x0000us |> should equal 1uy
    bus.Read 0x0FE8us |> ignore
    bus.Read 0x0000us |> should equal 6uy

[<Fact>]
let ``PpuBus.Read: 窓1 トリガ $1FE8 は 窓1($1000) のみ flip`` () =
    let bus, unit = wire ()
    unit.ApplyChrWrite(0xD000us, 2uy) // Bank1FD=2
    unit.ApplyChrWrite(0xE000us, 9uy) // Bank1FE=9
    bus.SetChrBanks(unit.ChrBankOffsets chrLen)

    bus.Read 0x1000us |> should equal 2uy
    bus.Read 0x1FE8us |> ignore
    bus.Read 0x1000us |> should equal 9uy
    bus.Read 0x0000us |> should equal 0uy

[<Fact>]
let ``PpuBus.Peek: ラッチ非駆動（副作用なし・デバッガ用）`` () =
    let bus, unit = wire ()
    unit.ApplyChrWrite(0xB000us, 1uy)
    unit.ApplyChrWrite(0xC000us, 6uy)
    bus.SetChrBanks(unit.ChrBankOffsets chrLen)

    bus.Peek 0x0FE8us |> ignore
    bus.Read 0x0000us |> should equal 1uy // 依然 FD=bank1

[<Fact>]
let ``PpuBus.Read: suppressDuringRender=false のとき render 中もラッチが flip`` () =
    let bus, unit = wire ()
    unit.ApplyChrWrite(0xB000us, 1uy)
    unit.ApplyChrWrite(0xC000us, 6uy)
    bus.SetChrBanks(unit.ChrBankOffsets chrLen)
    // MMC2 / MMC4 は SuppressDuringRender=false なので、描画中の読み出しでも onChrFetched が走る
    bus.SuppressA12 <- false
    bus.Read 0x0FE8us |> ignore
    bus.Read 0x0000us |> should equal 6uy

[<Fact>]
let ``PpuBus.Read: suppressA12=true のときは onChrFetched が走らない（他マッパーの render batch）`` () =
    let bus, unit = wire ()
    unit.ApplyChrWrite(0xB000us, 1uy)
    unit.ApplyChrWrite(0xC000us, 6uy)
    bus.SetChrBanks(unit.ChrBankOffsets chrLen)
    bus.SuppressA12 <- true
    bus.Read 0x0FE8us |> ignore
    bus.SuppressA12 <- false
    bus.Read 0x0000us |> should equal 1uy // flip していない（FD=bank1 のまま）
