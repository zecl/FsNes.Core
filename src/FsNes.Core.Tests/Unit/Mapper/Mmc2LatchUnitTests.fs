module FsNes.Core.Tests.Unit.Mapper.Mmc2LatchUnitTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

let private chr128k = 128 * 1024

[<Fact>]
let ``ApplyChrWrite: $B000-$E000 が対応レジスタを設定`` () =
    let u = Mmc2LatchUnit()
    u.ApplyChrWrite(0xB000us, 3uy) // Bank0FD
    u.ApplyChrWrite(0xD000us, 5uy) // Bank1FD
    // 初期 Latch0=FD/Latch1=FD → 窓0=bank3 / 窓1=bank5。
    let offs = u.ChrBankOffsets chr128k
    offs.[0] |> should equal (3 * 0x1000)
    offs.[4] |> should equal (5 * 0x1000)

[<Fact>]
let ``ApplyFetch: トリガで latch flip し true を返す`` () =
    let u = Mmc2LatchUnit()
    u.ApplyChrWrite(0xB000us, 1uy) // Bank0FD=1
    u.ApplyChrWrite(0xC000us, 6uy) // Bank0FE=6
    (u.ChrBankOffsets chr128k).[0] |> should equal (1 * 0x1000)
    u.ApplyFetch 0x0FE8us |> should equal true
    (u.ChrBankOffsets chr128k).[0] |> should equal (6 * 0x1000)

[<Fact>]
let ``ApplyFetch: 非トリガは false・状態不変`` () =
    let u = Mmc2LatchUnit()
    u.ApplyFetch 0x0000us |> should equal false
    u.ApplyFetch 0x1234us |> should equal false

[<Fact>]
let ``ApplyFetch: 同一ラッチへのトリガは変化なしで false`` () =
    let u = Mmc2LatchUnit()
    // 初期 Latch0=FD。$0FD8（→FD）は変化なし → false。
    u.ApplyFetch 0x0FD8us |> should equal false
    u.ApplyFetch 0x0FE8us |> should equal true
    u.ApplyFetch 0x0FE8us |> should equal false

[<Fact>]
let ``ApplyFetch: 窓0と窓1は独立に flip`` () =
    let u = Mmc2LatchUnit()
    u.ApplyFetch 0x1FE8us |> should equal true // 窓1 のみ FE へ
    u.ApplyFetch 0x1FE8us |> should equal false // 窓1 既 FE
    u.ApplyFetch 0x0FE8us |> should equal true // 窓0 は独立に FD→FE

[<Fact>]
let ``FullSnapshot/Restore: レジスタとラッチ選択を round-trip`` () =
    let u = Mmc2LatchUnit()
    u.ApplyChrWrite(0xB000us, 2uy)
    u.ApplyChrWrite(0xC000us, 7uy)
    u.ApplyChrWrite(0xD000us, 4uy)
    u.ApplyChrWrite(0xE000us, 9uy)
    u.ApplyFetch 0x0FE8us |> ignore // Latch0=FE
    let snap = u.FullSnapshot()

    let u2 = Mmc2LatchUnit()
    u2.Restore snap
    u2.ChrBankOffsets chr128k |> should equal (u.ChrBankOffsets chr128k)
    (u2.ChrBankOffsets chr128k).[0] |> should equal (7 * 0x1000)
