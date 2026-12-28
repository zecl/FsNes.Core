module FsNes.Core.Tests.Unit.Mapper.ChrBankOffsetsIntoTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu

// chrBankOffsetsInto が、マッパーごとに正しい MapperN を正しい引数で呼ぶかを、MapperN を直に呼んだ結果と比べて見る

/// mapper 番号から代表の State を 1 つ得る。Mapper.create を使うので、増えたマッパーも自動で対象に入る
let private mkCart (mapper: int) =
    { Header =
        { Mapper = mapper
          PrgBanks = 4
          ChrBanks = 8
          Mirror = Horizontal
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate<byte> (4 * 0x4000)
      ChrRom = Array.zeroCreate<byte> (8 * 0x2000)
      PrgRam = Array.zeroCreate<byte> 8192 }

/// サポートされている全 mapper 番号の (番号, 代表 State, Cartridge)。
let private allCases () =
    [ 0..255 ]
    |> List.choose (fun n ->
        let cart = mkCart n
        Mapper.create cart |> Option.map (fun state -> (n, state, cart)))

/// 呼ばれるべき MapperN の結果。match で書くと、マッパーを足したときの書き漏れをコンパイラが見つける
let private expectedFor (state: MapperState) (cart: Cartridge) : int[] =
    let linear () = Array.init 8 (fun i -> i * 0x400)

    match state with
    | Nrom
    | Nsf _
    | Uxrom _
    | Un1rom _
    | Bnrom _
    | Axrom _
    | Camerica _
    | Bf9096 _
    | InlNsf _
    | Vrc3 _
    | IremTamS1 _
    | Uxrom180 _
    | Sunsoft2 _ -> linear ()
    | Sunsoft89 s -> Mapper89.chrBankOffsets s cart
    | OekaKids u -> Mapper96.chrBankOffsets u.State
    | Mmc1 s
    | Mmc1a s ->
        let struct (off0, off1) = Mapper1.chrWindows s
        Array.init 8 (fun i -> if i < 4 then off0 + i * 0x400 else off1 + (i - 4) * 0x400)
    | Mmc3 s
    | TxSRom s -> Mapper4.chrBankOffsets s
    | Mmc2(_, latch)
    | Mmc4(_, latch) -> latch.ChrBankOffsets cart.ChrRom.Length
    | Vrc(s, v, _) -> Vrc.chrBankOffsets v s
    | Vrc1 s -> Vrc1.chrBankOffsets s cart
    | Vrc6(s, _, _, _) -> Vrc6.chrBankOffsets s
    | Vrc7(s, _, _, _) -> Vrc7.chrBankOffsets s
    | Namcot76 s -> Mapper76.chrBankOffsets s cart
    | Namcot108 s
    | Namcot3425 s -> Mapper206.chrBankOffsets s
    | Namco118 s -> Mapper88.chrBankOffsets s
    | Namcot3453(s, _) -> Mapper88.chrBankOffsets s
    | Namco163(s, _, _) -> Namco163.chrBankOffsets s cart
    | Cnrom s -> Mapper3.chrBankOffsets s cart
    | Cprom s -> Mapper13.chrBankOffsets s
    | Gxrom s -> Mapper66.chrBankOffsets s cart
    | JalecoJf11 s -> Mapper66.chrBankOffsets s cart
    | IremLrog017 s -> Mapper77.chrBankOffsets s cart
    | Namco210 s -> Mapper210.chrBankOffsets s cart
    | Colordreams s -> Mapper11.chrBankOffsets s cart
    | Bandai(s, _, _) -> BandaiFcg.chrBankOffsets s cart
    | Mmc5(s, _, _) -> Mapper5.chrBankOffsets s cart
    | Jaleco(s, _) -> Mapper18.chrBankOffsets s cart
    | Sunsoft(s, _, _) -> Fme7.chrBankOffsets s cart
    | Irem(s, _) -> Mapper65.chrBankOffsets s cart
    | TaitoX1005 s -> Mapper80.chrBankOffsets s cart
    | Sunsoft4 s -> Mapper68.chrBankOffsets s cart
    | Sunsoft3(s, _) -> Mapper67.chrBankOffsets s cart
    | TaitoTc0190 s
    | TaitoTc0690 s -> Mapper33.chrBankOffsets s cart
    | JalecoJf13 s -> Mapper86.chrBankOffsets s cart
    | JalecoJfxx s -> Mapper87.chrBankOffsets s cart
    | Sunsoft1 s -> Mapper184.chrBankOffsets s cart
    | CnromProtect s -> Mapper185.chrBankOffsets s cart
    | Bandai74161 s -> Mapper70.chrBankOffsets s cart
    | TaitoX1017 s -> Mapper82.chrBankOffsets s cart
    | JalecoJf17 s -> Mapper72.chrBankOffsets s cart
    | JalecoJf19 s -> Mapper72.chrBankOffsets s cart
    | JalecoJf16 s -> Mapper78.chrBankOffsets s cart
    | Nina001 s -> Mapper34.chrBankOffsets s
    | Action52 s -> Mapper228.chrBankOffsets s cart
    | Action53 s -> Mapper28.chrBankOffsets s cart
    | IremG101 s -> Mapper32.chrBankOffsets s cart

[<Fact>]
let ``chrBankOffsetsInto の dispatch は全 mapper で MapperN 直呼びと一致する`` () =
    let cases = allCases ()
    // create が壊れて一覧が空になると素通りするので、数の下限も見る
    cases.Length |> should be (greaterThan 40)

    for (n, state, cart) in cases do
        // 番兵で埋めてから呼び、8 要素の一部しか書かない実装を見つける
        let buf = Array.create 8 -1
        Mapper.chrBankOffsetsInto buf state cart

        let expected = expectedFor state cart

        for slot in 0..7 do
            if buf.[slot] <> expected.[slot] then
                failwithf
                    "mapper %d slot %d: dispatch=%d / MapperN 直呼び=%d（全 buf=%A / 期待=%A）"
                    n
                    slot
                    buf.[slot]
                    expected.[slot]
                    buf
                    expected

[<Fact>]
let ``chrBankOffsetsInto は 8 要素すべてを書く（番兵が 1 つも残らない）`` () =
    for (n, state, cart) in allCases () do
        let buf = Array.create 8 -1
        Mapper.chrBankOffsetsInto buf state cart

        if Array.exists (fun v -> v = -1) buf then
            failwithf "mapper %d: 番兵 -1 が残った＝書き漏らしスロットがある（buf=%A）" n buf

[<Fact>]
let ``MMC3 の chrBankOffsetsInto は CHR モード 0/1 両方で chrBankOffsets と一致する`` () =
    // 初期値のままだと全スロットが 0 付近で違いが出ないので、バンクに値を入れる
    let cart = mkCart 4

    for chrMode in [ 0x00uy; 0x80uy ] do
        let banks = [| 2uy; 4uy; 1uy; 3uy; 5uy; 7uy; 6uy; 0uy |]

        let state =
            Mmc3
                { Mapper4.initial with
                    BankSelect = chrMode
                    Banks = banks }

        let buf = Array.create 8 -1
        Mapper.chrBankOffsetsInto buf state cart

        buf |> should equal (expectedFor state cart)

// Mapper.create の初期値はバンクが 0 付近で、% の正規化が無くても通る。下の試験では実際のバンク数を超える値を入れる

[<Fact>]
let ``VRC1 の chrBankOffsetsInto は範囲外バンクでも chrBankOffsets と一致する（正規化を落としていない）`` () =
    // CHR 64KB = 4KB バンク 16 枚に、bank 37 / 99 を入れる
    let cart = mkCart 75

    let state =
        Vrc1
            { Vrc1.initial with
                Chr0 = 37
                Chr1 = 99 }

    let buf = Array.create 8 -1
    Mapper.chrBankOffsetsInto buf state cart
    buf |> should equal (expectedFor state cart)
    buf |> Array.iter (fun off -> off |> should be (lessThan cart.ChrRom.Length))

[<Fact>]
let ``Namco163 の chrBankOffsetsInto は範囲外バンクでも一致する（% numChr1k）`` () =
    let cart = mkCart 19
    let chr = Array.init 8 (fun i -> byte (200 + i)) // 1KB バンク 64 枚に対し 200 超＝要正規化

    let state =
        match Mapper.create cart with
        | Some(Namco163(s, irq, audio)) -> Namco163({ s with Chr = chr }, irq, audio)
        | other -> failwithf "expected Namco163, got %A" other

    let buf = Array.create 8 -1
    Mapper.chrBankOffsetsInto buf state cart
    buf |> should equal (expectedFor state cart)
    buf |> Array.iter (fun off -> off |> should be (lessThan cart.ChrRom.Length))

[<Fact>]
let ``MMC1 の chrBankOffsetsInto は 4KB/8KB 両モードで一致する`` () =
    let cart = mkCart 1

    for ctrl, chr0, chr1 in [ (0x00uy, 6uy, 0uy); (0x10uy, 5uy, 9uy) ] do
        let state =
            Mmc1
                { Mapper1.initial with
                    Control = ctrl
                    ChrBank0 = chr0
                    ChrBank1 = chr1 }

        let buf = Array.create 8 -1
        Mapper.chrBankOffsetsInto buf state cart
        buf |> should equal (expectedFor state cart)

[<Fact>]
let ``MMC2 の chrBankOffsetsInto はラッチの状態を反映して一致する（範囲外バンク込み）`` () =
    // FE 側のバンクは、ApplyFetch でラッチを FE へ切り替えないと使われない。
    // 値は下位 5bit にマスクされるので、範囲外として効くのは 16-31 だけ（33 は 1 になる）
    let cart = mkCart 9 // CHR 64KB = 4KB バンク 16 枚

    let state =
        match Mapper.create cart with
        | Some(Mmc2(s, latch)) ->
            latch.ApplyChrWrite(0xB000us, 3uy) // 窓0 FD（範囲内）
            latch.ApplyChrWrite(0xC000us, 21uy) // 窓0 FE（マスク後 21＝16 枚に対し範囲外＝要正規化）
            latch.ApplyChrWrite(0xD000us, 7uy) // 窓1 FD（範囲内）
            latch.ApplyChrWrite(0xE000us, 26uy) // 窓1 FE（マスク後 26＝同上）
            // $0FE8 = 窓0、$1FE8 = 窓1 のラッチを FE へ
            latch.ApplyFetch(0x0FE8us) |> ignore
            latch.ApplyFetch(0x1FE8us) |> ignore
            Mmc2(s, latch)
        | other -> failwithf "expected Mmc2, got %A" other

    let buf = Array.create 8 -1
    Mapper.chrBankOffsetsInto buf state cart
    let expected = expectedFor state cart
    buf |> should equal expected
    // 窓0 は 21%16=5、窓1 は 26%16=10
    buf.[0] |> should equal (5 * 0x1000)
    buf.[4] |> should equal (10 * 0x1000)
    buf |> Array.iter (fun off -> off |> should be (lessThan cart.ChrRom.Length))
