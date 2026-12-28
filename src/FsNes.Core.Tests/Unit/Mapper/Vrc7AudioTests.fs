module FsNes.Core.Tests.Unit.Mapper.Vrc7AudioTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// VRC7 に内蔵の OPLL（YM2413 互換）の FM 音源

/// $9010 addr → $9030 data の 1 レジスタ書込。
let private writeReg (a: Vrc7Audio) (reg: int) (value: int) =
    a.SetAddr(byte reg)
    a.WriteData(byte value)

/// cycles サイクル進めるあいだの最大の Level。1 点だけ読むと、波が 0 を横切る所に当たることがある
let private maxLevelOver (a: Vrc7Audio) (cycles: int) =
    let mutable mx = 0

    for _ in 1..cycles do
        a.TickCpuCycle()
        mx <- max mx a.Level

    mx

/// ch を鳴らす設定（instrument/volume/fnum/block/key-on）。
let private keyOnChannel (a: Vrc7Audio) (ch: int) (inst: int) =
    writeReg a (0x30 + ch) ((inst <<< 4) ||| 0x0) // instrument + volume=0(最大)
    writeReg a (0x10 + ch) 0x55 // F-num lo
    writeReg a (0x20 + ch) (0x10 ||| (0x4 <<< 1) ||| 0x01) // key-on + block=4 + F-num hi

[<Fact>]
let ``初期状態は Level=0（key-on 無し）`` () =
    let a = Vrc7Audio()
    a.Level |> should equal 0
    maxLevelOver a 720 |> should equal 0 // 10 sample 分 tick しても無音

[<Fact>]
let ``key-on した ch は tick 後 Level>0（attack で carrier が開く）`` () =
    let a = Vrc7Audio()
    keyOnChannel a 0 1 // ch0・instrument 1(Violin)
    // attack が開くまで進める（72 サイクルで 1 sample）
    let mx = maxLevelOver a (72 * 60)
    mx |> should be (greaterThan 0)

[<Fact>]
let ``carrier は正負両方に振れる`` () =
    let a = Vrc7Audio()
    keyOnChannel a 0 1 // instrument 1

    let levels =
        [ for _ in 1 .. (72 * 120) do
              a.TickCpuCycle()
              yield a.Level ]

    levels |> List.exists (fun l -> l > 0) |> should equal true // 正の半波
    levels |> List.exists (fun l -> l < 0) |> should equal true

[<Fact>]
let ``carrier の基音周波数が実 OPLL の期待値と一致する（オクターブずれを検出）`` () =
    // fnum=0x155 block=4 → f = fnum*3579545/(72*2^(19-block)) ≈ 517Hz。sample rate は CPU/72
    let a = Vrc7Audio()
    keyOnChannel a 0 1 // fnum=0x155 block=4 inst1

    for _ in 1 .. (72 * 40) do
        a.TickCpuCycle() // attack を開かせる

    let sampleRate = 1789773.0 / 72.0
    let expected = float 0x155 * 3579545.0 / (72.0 * (2.0 ** float (19 - 4)))
    let mutable prev = a.Level
    let crossings = System.Collections.Generic.List<int>()

    for i in 1 .. (72 * 400) do
        a.TickCpuCycle()

        if i % 72 = 0 then
            let v = a.Level

            if prev <= 0 && v > 0 then
                crossings.Add(i / 72)

            prev <- v

    let periods =
        [ for k in 1 .. crossings.Count - 1 -> crossings.[k] - crossings.[k - 1] ]
        |> List.filter (fun p -> p > 2)
        |> List.sort

    periods.Length |> should be (greaterThan 0)
    let measuredHz = sampleRate / float periods.[periods.Length / 2]
    let ratio = measuredHz / expected
    // 1 オクターブ上（2.0 倍）を除ける幅
    ratio |> should be (greaterThan 0.5)
    ratio |> should be (lessThan 1.5)

[<Fact>]
let ``key-on 前は無音・key-on 後に鳴る（対照）`` () =
    let a = Vrc7Audio()
    // instrument/fnum は設定するが key-on しない → 無音。
    writeReg a 0x30 (1 <<< 4) // inst1 vol0
    writeReg a 0x10 0x55
    writeReg a 0x20 ((0x4 <<< 1) ||| 0x01) // block+fnum hi・key-on bit 立てない
    maxLevelOver a (72 * 60) |> should equal 0
    writeReg a 0x20 (0x10 ||| (0x4 <<< 1) ||| 0x01)
    maxLevelOver a (72 * 60) |> should be (greaterThan 0)

[<Fact>]
let ``決定論: 同じ書込+tick 列で Level が一致する`` () =
    let run () =
        let a = Vrc7Audio()
        keyOnChannel a 2 5 // ch2・instrument 5

        [ for _ in 1 .. (72 * 40) ->
              a.TickCpuCycle()
              a.Level ]

    run () |> should equal (run ())

[<Fact>]
let ``silence で Level が 0 にゲートされる`` () =
    let a = Vrc7Audio()
    keyOnChannel a 0 1
    maxLevelOver a (72 * 60) |> should be (greaterThan 0) // 鳴っている
    a.SetSilence true
    a.Level |> should equal 0 // 即 0
    maxLevelOver a (72 * 10) |> should equal 0 // tick しても 0

[<Fact>]
let ``FullSnapshot→Restore で後続 Level が一致する（mid-tick round-trip）`` () =
    let src = Vrc7Audio()
    keyOnChannel src 0 3 // ch0・instrument 3(Piano)
    maxLevelOver src (72 * 20) |> ignore // mid-attack で止める
    let snap = src.FullSnapshot()

    let dst = Vrc7Audio()
    dst.Restore snap

    let seqOf (a: Vrc7Audio) =
        [ for _ in 1 .. (72 * 20) ->
              a.TickCpuCycle()
              a.Level ]

    seqOf dst |> should equal (seqOf src)

[<Fact>]
let ``register decode: instrument 番号がスナップショットに反映される`` () =
    let a = Vrc7Audio()
    writeReg a 0x30 ((7 <<< 4) ||| 0x3) // ch0 inst=7 vol=3
    writeReg a 0x21 0xBB // ch1 fnum hi/block/keyon/sustain（bit4=1）
    let s = a.FullSnapshot()
    s.ChInst.[0] |> should equal 7
    s.ChVol.[0] |> should equal 3
    s.ChBlock.[1] |> should equal ((0xBB >>> 1) &&& 0x07)
    s.ChKeyOn.[1] |> should equal true // 0xBB bit4=1

[<Fact>]
let ``feedback(FB) が波形を変える（FB=0 と FB=7 で level 列が異なる）`` () =
    // MUL=1 / TL=0 / AR=15 / carrier vol=最大。feedback は modulator の自己変調ゆえ carrier FM が変わる。
    let runWithFb (fb: int) =
        let a = Vrc7Audio()
        writeReg a 0x00 0x01 // MOD: MUL=1
        writeReg a 0x01 0x01 // CAR: MUL=1
        writeReg a 0x02 0x00 // MOD: KSL=0 TL=0
        writeReg a 0x03 (fb &&& 0x07) // CAR: FB=fb（上位 bit は 0）
        writeReg a 0x04 0xF0 // MOD: AR=15 DR=0
        writeReg a 0x05 0xF0 // CAR: AR=15 DR=0
        writeReg a 0x06 0x00 // MOD: SL=0 RR=0
        writeReg a 0x07 0x00 // CAR: SL=0 RR=0
        keyOnChannel a 0 0 // ch0・inst0(custom)・vol=最大

        [ for _ in 1 .. (72 * 80) ->
              a.TickCpuCycle()
              a.Level ]

    let noFb = runWithFb 0
    let maxFb = runWithFb 7
    noFb |> should not' (equal maxFb)
    // 無音どうしの比較になっていないことを確かめる
    noFb |> List.exists (fun l -> l <> 0) |> should equal true
    maxFb |> List.exists (fun l -> l <> 0) |> should equal true

[<Fact>]
let ``custom patch の FB(byte3 bits0-2) が snapshot に往復する`` () =
    let a = Vrc7Audio()
    writeReg a 0x03 0x07 // custom byte3: FB=7
    let s = a.FullSnapshot()
    s.Custom.[3] |> should equal 0x07uy

[<Fact>]
let ``FB≠0 の音色でも FullSnapshot→Restore で後続 Level が一致する（feedback 履歴の往復）`` () =
    let src = Vrc7Audio()
    keyOnChannel src 0 4 // ch0・instrument 4(Flute・FB=7)
    maxLevelOver src (72 * 20) |> ignore // mid-attack で止める（feedback 履歴が warm な状態）
    let snap = src.FullSnapshot()

    let dst = Vrc7Audio()
    dst.Restore snap

    let seqOf (a: Vrc7Audio) =
        [ for _ in 1 .. (72 * 20) ->
              a.TickCpuCycle()
              a.Level ]

    seqOf dst |> should equal (seqOf src)

[<Fact>]
let ``空の配列を Restore しても落ちず、長さは固定のまま`` () =
    let a = Vrc7Audio()
    let before = a.FullSnapshot()

    a.Restore
        { before with
            Custom = [||]
            ChFnum = [||]
            ChBlock = [||]
            ChInst = [||]
            ChVol = [||]
            ChKeyOn = [||]
            ChSustain = [||]
            OpPhase = [||]
            OpEnv = [||]
            OpEgState = [||]
            ModFb0 = [||]
            ModFb1 = [||] }

    a.FullSnapshot() |> should equal before
