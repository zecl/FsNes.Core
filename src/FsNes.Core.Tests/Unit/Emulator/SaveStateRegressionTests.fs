module FsNes.Core.Tests.Unit.Emulator.SaveStateRegressionTests

open System.Text
open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Emulator
open FsNes.Core.Emulator.SaveStateDto

/// NROM の最小合成カートリッジ。chrRom 長 0 = CHR-RAM、>0 = CHR-ROM。
let private synthCart (chrRom: byte[]) : Cartridge =
    { Header =
        { Mapper = 0
          PrgBanks = 1
          ChrBanks = (if chrRom.Length = 0 then 0 else 1)
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate 16384
      ChrRom = chrRom
      PrgRam = Array.zeroCreate 8192 }

/// 合成 machine。step はしない
let private synthMachine (chrRom: byte[]) : NesMachine =
    NesMachine.fromCartridge (synthCart chrRom) Nrom

/// nonTrivialDto が DTO に入れる MMC3 の banking。machine の側も同じ値で組むと、ChrBanks と合う
let private mmc3NonTrivial: Mapper4.State =
    { BankSelect = 0x86uy
      Banks = [| 0uy; 2uy; 4uy; 6uy; 1uy; 3uy; 5uy; 7uy |]
      Mirror = Horizontal
      PrgRamProtect = 0xC0uy }

/// MMC3 の合成 machine。Kind と ChrBanks は DTO でなく ROM とマッパーから決まるので、
/// MMC3 の banking を復元する試験は machine の側も MMC3 で組む
let private synthMachineMmc3 () : NesMachine =
    NesMachine.fromCartridge (synthCart [||]) (Mmc3 mmc3NonTrivial)

let private fill n (f: int -> byte) : byte[] = Array.init n f

/// 全部の欄を fresh の初めの値と違う値にした DTO。同じ値だと、戻し忘れても往復が一致してしまう。
/// lengths と RomHash は machine のものを残す
let private nonTrivialDto (machine: NesMachine) : SaveState =
    let d = SaveState.toDto machine

    { d with
        RomName = ""
        Cpu =
            { d.Cpu with
                A = 0x11uy
                X = 0x22uy
                Y = 0x33uy
                SP = 0x44uy
                PC = 0xC5A0us
                P = 0xA5uy
                Cycles = 987654UL
                IrqDelay = 2 }
        Sync =
            { d.Sync with
                WantNmi = true
                LastNmi = true
                WantIrq = true
                LastIrq = true
                BusAccessCount = 3 }
        Controllers =
            d.Controllers
            |> Array.mapi (fun i c ->
                { c with
                    Buttons = byte (0xA5 + i)
                    Strobe = (i = 0)
                    ShiftIndex = 3 + i })
        Apu =
            { d.Apu with
                // fresh は true
                EvenCycle = false
                FrameIrq = true
                SampleAcc = 123456L
                FrameCounter =
                    { d.Apu.FrameCounter with
                        Mode5Step = true
                        IrqInhibit = true
                        Cycle = 9999
                        ResetDelay = 3 }
                // Pulse1 は各欄の上限。幅より狭いマスクを入れると往復が割れる。
                // Pulse2 は別の値。Pulse1 と入れ替わると往復が割れる
                Pulse1 =
                    { d.Apu.Pulse1 with
                        Duty = 3 // 2bit の上限
                        LengthHalt = true
                        ConstantVolume = true
                        Volume = 15 // 4bit の上限
                        SweepEnabled = true
                        SweepPeriod = 7 // 3bit の上限
                        SweepNegate = true
                        SweepShift = 7 // 3bit の上限
                        SweepReload = true
                        SweepDivider = 6
                        TimerPeriod = 0x7FF // 11bit の上限
                        TimerValue = 0x5A5
                        DutyStep = 7 // 8 ステップの上限
                        LengthCounter = 254 // 長さテーブルの最大
                        EnvelopeStart = true
                        EnvelopeDivider = 15
                        EnvelopeDecay = 15
                        Enabled = true }
                Pulse2 =
                    { d.Apu.Pulse2 with
                        Duty = 2 // Pulse1 と別の値
                        LengthHalt = true
                        ConstantVolume = true
                        Volume = 9
                        SweepEnabled = true
                        SweepPeriod = 5
                        SweepNegate = true
                        SweepShift = 3
                        SweepReload = true
                        SweepDivider = 4
                        TimerPeriod = 0x3C1
                        TimerValue = 0x2B2
                        DutyStep = 5
                        LengthCounter = 20
                        EnvelopeStart = true
                        EnvelopeDivider = 11
                        EnvelopeDecay = 6
                        Enabled = true }
                Triangle =
                    { d.Apu.Triangle with
                        LengthHalt = true
                        LinearReloadValue = 127 // 7bit の上限
                        LinearReload = true
                        LinearCounter = 127
                        TimerPeriod = 0x7FF
                        TimerValue = 0x321
                        SequenceStep = 31 // 32 ステップの上限
                        LengthCounter = 254
                        Enabled = true }
                Noise =
                    { d.Apu.Noise with
                        LengthHalt = true
                        ConstantVolume = true
                        Volume = 15
                        Mode1 = true
                        TimerPeriod = 4068 // 周期テーブルの最大
                        TimerValue = 0x111
                        Shift = 0x7FFF // 15bit LFSR の上限
                        LengthCounter = 254
                        EnvelopeStart = true
                        EnvelopeDivider = 15
                        EnvelopeDecay = 15
                        Enabled = true }
                Dmc =
                    { d.Apu.Dmc with
                        IrqEnabled = true
                        Loop = true
                        RatePeriod = 54 // レートの表の末尾。先頭（428）は fresh と同じ
                        RateValue = 213
                        OutputLevel = 127 // 7bit の上限
                        SampleAddress = 0xFFC0
                        BytesRemaining = 4081 // 最大サンプル長
                        StartAddress = 0xDF40 // 0xC000 は fresh と同じ
                        StartLength = 4081
                        SampleBuffer = 0xA5
                        ShiftReg = 0x5A
                        BitsRemaining = 8
                        Silence = false // fresh は true
                        Irq = true
                        Enabled = true
                        DmaDelay = 3 } }
        FrameIrqClear = true
        DmcStopPlan = 0x16
        DmcLateDma = 2
        Ram = fill d.Ram.Length (fun i -> byte (i % 256))
        PrgRam = fill d.PrgRam.Length (fun i -> byte ((i * 3) % 256))
        Vram = fill d.Vram.Length (fun i -> byte ((i * 7) % 256))
        Palette = fill d.Palette.Length (fun i -> byte ((0x0D + i) % 64))
        ChrRam = fill d.ChrRam.Length (fun i -> byte ((i * 5) % 256))
        Ppu =
            { d.Ppu with
                Ctrl = 0x90uy
                Mask = 0x1Euy
                Status = 0x40uy
                OamAddr = 0x20uy
                Oam = fill 256 (fun i -> byte ((i * 11) % 256))
                V = 0x2ABCus
                T = 0x1DEFus
                X = 0x05uy
                W = true
                ScrollX = 0x33uy
                ScrollY = 0x77uy
                Scanline = 120
                Cycle = 200
                FrameCount = 4242UL
                OpenBus = 0x3Cuy
                BgLine = fill d.Ppu.BgLine.Length (fun i -> byte ((i * 13) % 256)) }
        Mapper = SaveState.mapperToDto (Mmc3 mmc3NonTrivial)
        Mmc3Irq =
            { Latch = 0x5Auy
              Counter = 0x2Cuy
              Enabled = true
              ReloadPending = true
              LastA12 = false
              Pending = true
              LowCycles = 9
              PendingFromSchedule = true
              DelayRemaining = 7 } }

[<Fact>]
let ``版不一致の JSON は deserialize で Error`` () =
    let dto =
        { SaveState.toDto (synthMachine [||]) with
            FormatVersion = Sunsoft5BWaveFormatVersion + 1 }

    match SaveState.deserialize (SaveState.serialize dto) with
    | Ok _ -> failwith "版不一致が受理された"
    | Error _ -> ()

[<Fact>]
let ``版不一致の DTO は applyDto が machine を触る前に Error`` () =
    let m = synthMachine [||]

    let dto =
        { SaveState.toDto m with
            FormatVersion = Sunsoft5BWaveFormatVersion + 1 }

    match SaveState.applyDto m dto with
    | Ok _ -> failwith "版不一致が受理された"
    | Error _ -> ()

// 前の版は、8 ビットを鳴らし終えてから次のバイトへ移るまで BitsRemaining = 0 で待っていた
[<Fact>]
let ``DMC のバイトの境目で保存した古いセーブを読んでも、余分な 1 ビットは鳴らない`` () =
    let m = synthMachine [||]
    let d = SaveState.toDto m

    let dto =
        { d with
            Apu =
                { d.Apu with
                    Dmc =
                        { d.Apu.Dmc with
                            OutputLevel = 64
                            RateValue = 1
                            ShiftReg = 0
                            BitsRemaining = 0
                            Silence = false
                            SampleBuffer = 0xFF } } }

    match SaveState.applyDto m dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let dmc = (NesMachine.apu loaded).Dmc
        FsNes.Core.Apu.DmcChannel.clockTimer dmc |> ignore

        (dmc.OutputLevel, dmc.SampleBuffer, dmc.BitsRemaining)
        |> should equal (64, -1, 8)

[<Fact>]
let ``別 ROM ハッシュは applyDto で拒否される（合成 machine）`` () =
    let m = synthMachine [||]

    let dto =
        { SaveState.toDto m with
            RomHash = "deadbeef" }

    match SaveState.applyDto m dto with
    | Ok _ -> failwith "別 ROM ハッシュが拒否されなかった"
    | Error _ -> ()

[<Fact>]
let ``romHash は PrgRom/ChrRom に敏感（別 ROM は別ハッシュ・同 ROM は同ハッシュ）`` () =
    let a = synthCart [||]
    let b = synthCart [||]
    SaveState.romHash a |> should equal (SaveState.romHash b)

    let c =
        { a with
            PrgRom = Array.append [| 0xFFuy |] a.PrgRom.[1..] }

    SaveState.romHash c |> should not' (equal (SaveState.romHash a))

[<Fact>]
let ``空文字列 JSON(null) は deserialize で Error`` () =
    match SaveState.deserialize (Encoding.UTF8.GetBytes "null") with
    | Ok _ -> failwith "null が受理された"
    | Error _ -> ()

[<Fact>]
let ``空バイト列は deserialize で Error`` () =
    match SaveState.deserialize [||] with
    | Ok _ -> failwith "空バイト列が受理された"
    | Error _ -> ()

[<Fact>]
let ``非自明 DTO は serialize→deserialize→再serialize が冪等（全フィールド STJ 往復）`` () =
    let dto = nonTrivialDto (synthMachine [||])
    let b1 = SaveState.serialize dto

    match SaveState.deserialize b1 with
    | Error e -> failwith $"deserialize 失敗: {e}"
    | Ok back ->
        let b2 = SaveState.serialize back
        Assert.Equal<byte[]>(b1, b2)

[<Fact>]
let ``nonTrivialDto の APU は fresh と全フィールドが異なる`` () =
    let m = synthMachine [||]
    let fresh = SaveState.toDto m
    let dto = nonTrivialDto m

    // IsPulse1 は fresh の値が正しいので、同じでよい
    let allowed = set [ "Pulse1.IsPulse1"; "Pulse2.IsPulse1" ]

    // GetRecordFields の戻りと obj の引数は objnull になって nullness の検査に掛かる（FS3261）ので、'T で受けて文字列で比べる
    let rendered (o: 'T) =
        Microsoft.FSharp.Reflection.FSharpValue.GetRecordFields(nonNull (box o))
        |> Array.map (sprintf "%A")

    let fieldPairs (label: string) (a: 'T) (b: 'T) =
        Array.zip3
            (Microsoft.FSharp.Reflection.FSharpType.GetRecordFields(typeof<'T>)
             |> Array.map (fun p -> p.Name))
            (rendered a)
            (rendered b)
        |> Array.map (fun (n, x, y) -> ($"{label}.{n}", x, (x = y)))
        |> List.ofArray

    let all =
        fieldPairs "Apu" dto.Apu fresh.Apu
        @ fieldPairs "FrameCounter" dto.Apu.FrameCounter fresh.Apu.FrameCounter
        @ fieldPairs "Pulse1" dto.Apu.Pulse1 fresh.Apu.Pulse1
        @ fieldPairs "Pulse2" dto.Apu.Pulse2 fresh.Apu.Pulse2
        @ fieldPairs "Triangle" dto.Apu.Triangle fresh.Apu.Triangle
        @ fieldPairs "Noise" dto.Apu.Noise fresh.Apu.Noise
        @ fieldPairs "Dmc" dto.Apu.Dmc fresh.Apu.Dmc

    // 見た欄の数。Apu 9 + FrameCounter 4 + Pulse 19x2 + Triangle 9 + Noise 12 + Dmc 16 = 88
    all.Length |> should equal 88

    let same =
        all
        |> List.filter (fun (name, _, isSame) -> isSame && not (allowed.Contains name))
        |> List.map (fun (name, value, _) -> $"{name} = {value}")

    if not (List.isEmpty same) then
        // 補間文字列の中には引用符付きの文字列を置けない（FS3373）
        let names = String.concat " / " same
        failwith $"fresh と同値のフィールドが {same.Length} 件（そこだけネットに穴が開く）: {names}"

[<Fact>]
let ``applyDto→toDto は全動的フィールドを往復する（CHR-RAM 機・ROM 不要）`` () =
    let dto = nonTrivialDto (synthMachineMmc3 ())
    let fresh = synthMachineMmc3 () // 同じ ROM の別の machine

    match SaveState.applyDto fresh dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        // toDto の RomName は空なので、dto の側も空のまま比べられる
        let re = SaveState.serialize (SaveState.toDto loaded)
        Assert.Equal<byte[]>(SaveState.serialize dto, re)

[<Fact>]
let ``applyDto→toDto は CHR-ROM 機（CHR-RAM 無し）でも往復する`` () =
    let chrRom = fill 8192 (fun i -> byte ((i * 17) % 256))
    let src = synthMachine chrRom
    let d0 = SaveState.toDto src
    // CHR-ROM は変わらないのでセーブに入らない
    d0.ChrRam |> Array.isEmpty |> should equal true

    let dto =
        { d0 with
            RomName = ""
            Ram = fill d0.Ram.Length (fun i -> byte ((i * 9) % 256)) }

    let fresh = synthMachine chrRom

    match SaveState.applyDto fresh dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let re = SaveState.serialize (SaveState.toDto loaded)
        Assert.Equal<byte[]>(SaveState.serialize dto, re)

[<Fact>]
let ``applyDto はロード先の AudibleMask を残す（チャンネルミュートがロードで消えない）`` () =
    // ApuDto と ch の名前がぶつかるので、FsNes.Core.Apu は open せずに完全修飾で書く
    let muted =
        { FsNes.Core.Apu.AudibleMask.allOn with
            Triangle = false
            Dmc = false }

    // AudibleMask は DTO に載らない
    let dto = nonTrivialDto (synthMachine [||])

    let target = synthMachine [||] |> NesMachine.withAudibleMask muted

    match SaveState.applyDto target dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded -> (NesMachine.apu loaded).AudibleMask |> should equal muted

[<Fact>]
let ``音量が範囲の外の DTO を読み込んでも、音の表の外を引かずに進む`` () =
    let d = nonTrivialDto (synthMachine [||])

    let pulse (p: PulseDto) =
        { p with
            Enabled = true
            LengthCounter = 100
            TimerPeriod = 0x100
            Volume = 5000
            EnvelopeDecay = 5000 }

    let wild =
        { d with
            Apu =
                { d.Apu with
                    Pulse1 = pulse d.Apu.Pulse1
                    Pulse2 = pulse d.Apu.Pulse2
                    Noise =
                        { d.Apu.Noise with
                            Enabled = true
                            LengthCounter = 100
                            Volume = -7
                            EnvelopeDecay = 5000 }
                    Dmc = { d.Apu.Dmc with OutputLevel = 99999 } } }

    match SaveState.applyDto (synthMachine [||]) wild with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded -> FsNes.Core.Apu.Apu.advance (NesMachine.apu loaded) 30000 |> ignore

[<Theory>]
[<InlineData(-10_000_000L)>]
[<InlineData(System.Int64.MinValue)>]
[<InlineData(System.Int64.MaxValue)>]
let ``サンプルの端数が範囲の外の DTO を読み込んでも、音の合計があふれない`` (acc: int64) =
    let d = nonTrivialDto (synthMachine [||])

    let wild =
        { d with
            Apu =
                { d.Apu with
                    SampleAcc = acc
                    Pulse1 = { d.Apu.Pulse1 with Enabled = false }
                    Pulse2 = { d.Apu.Pulse2 with Enabled = false }
                    Triangle = { d.Apu.Triangle with TimerPeriod = 0 }
                    Noise = { d.Apu.Noise with Enabled = false }
                    Dmc =
                        { d.Apu.Dmc with
                            OutputLevel = 127
                            Silence = true
                            SampleBuffer = -1
                            BytesRemaining = 0 } } }

    match SaveState.applyDto (synthMachine [||]) wild with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let apu = NesMachine.apu loaded
        FsNes.Core.Apu.Apu.advance apu 4000 |> ignore
        let _, pcm = FsNes.Core.Apu.Apu.drainPcm apu
        let held = int16 (FsNes.Core.Apu.Mixer.mix 0 0 0 0 127 * 32767.0)
        pcm.Length |> should be (greaterThan 90)
        pcm |> Array.filter (fun v -> abs (int v - int held) > 1) |> should be Empty

[<Fact>]
let ``applyDto は PrgRam 長が過小でも安全（min blit・先頭のみ復元）`` () =
    let m = synthMachine [||]
    let d0 = SaveState.toDto m
    // 写すのは min(4096, 8192) = 4096 バイト
    let shortLen = d0.PrgRam.Length / 2

    let dto =
        { d0 with
            PrgRam = fill shortLen (fun _ -> 0xABuy) }

    match SaveState.applyDto m dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let pr = (NesMachine.cartridge loaded).PrgRam
        pr.Length |> should equal d0.PrgRam.Length // machine 側の長さは不変
        pr.[0] |> should equal 0xABuy // 先頭は復元された
        pr.[shortLen - 1] |> should equal 0xABuy

[<Fact>]
let ``applyDto は Ram 長が過大でもクラッシュしない（min blit）`` () =
    let m = synthMachine [||]
    let d0 = SaveState.toDto m
    // 写すのは min(4096, 2048) = 2048 バイト
    let longLen = d0.Ram.Length * 2

    let dto =
        { d0 with
            Ram = fill longLen (fun _ -> 0xCDuy) }

    match SaveState.applyDto m dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let ram = NesMachine.ram loaded
        ram.Length |> should equal d0.Ram.Length
        ram.[0] |> should equal 0xCDuy

// int[] の要素は CHR のオフセットになる。負のまま入ると PpuBus の添字が負になる。
// 負の値の試験はマスクを外すと赤、幅ぴったりの値の試験はマスクを狭めると赤になる

/// 復元で int[] を通す 7 つの欄。mask は書き込み側の write から決めた幅
let private intArrayFields: (string * int * int * (int[] -> int[])) list =
    [ ("Mmc5.ChrBanks", // Mapper5.write $5120-$5127 が `cb.[i] <- int value`（value: byte）
       8,
       0xFF,
       (fun a ->
           let m = Mmc5({ Mapper5.initial with ChrBanks = a }, Mmc5Runtime(), Mmc5Irq())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Mmc5(s, _, _) -> s.ChrBanks
           | other -> failwithf "expected Mmc5, got %A" other))
      ("Vrc.Chr", // Vrc.write は hi=(v &&& 0x1F) <<< 4、lo=v &&& 0x0F で 9 bit
       8,
       0x1FF,
       (fun a ->
           let m = Vrc({ Vrc.initial with Chr = a }, Vrc.variantFor 21, VrcIrq())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Vrc(s, _, _) -> s.Chr
           | other -> failwithf "expected Vrc, got %A" other))
      ("Vrc6.Chr", // Vrc6.write が `chr.[idx] <- int value`
       8,
       0xFF,
       (fun a ->
           let m =
               Vrc6({ Vrc6.initial with Chr = a }, Vrc6.variantFor6 24, VrcIrq(), Vrc6Audio())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Vrc6(s, _, _, _) -> s.Chr
           | other -> failwithf "expected Vrc6, got %A" other))
      ("Vrc7.Chr", // Vrc7.write が `chr.[bank] <- int value`
       8,
       0xFF,
       (fun a ->
           let m =
               Vrc7({ Vrc7.initial with Chr = a }, Vrc7.variantFor7 85, VrcIrq(), Vrc7Audio())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Vrc7(s, _, _, _) -> s.Chr
           | other -> failwithf "expected Vrc7, got %A" other))
      ("Bandai.Chr", // BandaiFcg.write が `chr.[reg] <- int value`
       8,
       0xFF,
       (fun a ->
           let m =
               Bandai({ BandaiFcg.initial with Chr = a }, BandaiFcgIrq(), SerialEeprom(C24C02))

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Bandai(s, _, _) -> s.Chr
           | other -> failwithf "expected Bandai, got %A" other))
      ("Jaleco.Prg", // Mapper18.setNibble が 2 ニブル（(cur &&& 0xF0) ||| (v &&& 0x0F)）
       3,
       0xFF,
       (fun a ->
           let m = Jaleco({ Mapper18.initial with Prg = a }, JalecoSs88006Irq())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Jaleco(s, _) -> s.Prg
           | other -> failwithf "expected Jaleco, got %A" other))
      ("Jaleco.Chr", // 同上
       8,
       0xFF,
       (fun a ->
           let m = Jaleco({ Mapper18.initial with Chr = a }, JalecoSs88006Irq())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Jaleco(s, _) -> s.Chr
           | other -> failwithf "expected Jaleco, got %A" other)) ]

[<Fact>]
let ``MapperDto の int[] は 7 本（増えたら幅の一覧にも足す）`` () =
    // 一覧は手で並べたものなので、DTO の欄を名前ごと突き合わせる
    let onDto =
        Microsoft.FSharp.Reflection.FSharpType.GetRecordFields(typeof<MapperDto>)
        |> Array.filter (fun p -> p.PropertyType = typeof<int[]>)
        |> Array.map (fun p -> p.Name)
        |> Array.sort
        |> List.ofArray

    let want =
        [ "BandaiChr"
          "JalecoChr"
          "JalecoPrg"
          "Mmc5ChrBanks"
          "Vrc6Chr"
          "Vrc7Chr"
          "VrcChr" ]

    onDto |> should equal want
    intArrayFields.Length |> should equal 7

[<Fact>]
let ``int[] の要素は復元で幅に落ちる（負を入れる・マスクを外したら赤）`` () =
    // -1 は全ビットが立つので、復元後は mask そのものになる
    let bad =
        [ for (label, n, mask, restore) in intArrayFields do
              let got = restore (Array.create n -1)

              if got.Length <> n then
                  yield $"{label} の長さが {got.Length}（{n} のはず）"

              for i in 0 .. (min n got.Length) - 1 do
                  if got.[i] <> mask then
                      yield $"{label}.[{i}] = {got.[i]}（{mask} のはず）" ]

    intArrayFields.Length |> should equal 7 // 1 つも見ずに緑になるのを防ぐ

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"復元で幅に落ちていない要素が {bad.Length} 件: {names}"

[<Fact>]
let ``幅ぴったりの値は復元で素通しする（マスクを狭めたら赤）`` () =
    let bad =
        [ for (label, n, mask, restore) in intArrayFields do
              let src = Array.init n (fun i -> mask - i) // 上限とその近く
              let got = restore src

              for i in 0 .. (min n got.Length) - 1 do
                  if got.[i] <> src.[i] then
                      yield $"{label}.[{i}] = {got.[i]}（{src.[i]} のはず）" ]

    intArrayFields.Length |> should equal 7

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"合法な値が復元で書き換わった要素が {bad.Length} 件: {names}"

// 合法な値の往復だけでは、マスクを外しても緑のままになる

/// APU の 1 つの欄へ値を入れ、applyDto → toDto で戻す
let private apuRoundTrip (inject: ApuDto -> ApuDto) (read: ApuDto -> int) : int =
    let m = synthMachine [||]
    let d = SaveState.toDto m

    match SaveState.applyDto m { d with Apu = inject d.Apu } with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded -> read (SaveState.toDto loaded).Apu

/// 復元で幅に落とすスカラー 6 つ。mask は書き込み側から決めた幅。
/// 手で並べた一覧なので、実装にマスクを足したらここにも足す
let private scalarFields: (string * int * (int -> int)) list =
    [ ("Apu.Pulse1.Duty", // $4000 の bit 6-7
       0x3,
       (fun v ->
           apuRoundTrip
               (fun a ->
                   { a with
                       Pulse1 = { a.Pulse1 with Duty = v } })
               (fun a -> a.Pulse1.Duty)))
      ("Apu.Pulse1.DutyStep", // 8 ステップ
       0x7,
       (fun v ->
           apuRoundTrip
               (fun a ->
                   { a with
                       Pulse1 = { a.Pulse1 with DutyStep = v } })
               (fun a -> a.Pulse1.DutyStep)))
      ("Apu.Triangle.SequenceStep", // 32 ステップ
       0x1F,
       (fun v ->
           apuRoundTrip
               (fun a ->
                   { a with
                       Triangle = { a.Triangle with SequenceStep = v } })
               (fun a -> a.Triangle.SequenceStep)))
      ("Mapper.Sunsoft.Command", // $8000 の下位 4 bit
       0x0F,
       (fun v ->
           let m = Sunsoft({ Fme7.initial with Command = v }, Fme7Irq(), Fme75BAudio())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Sunsoft(s, _, _) -> s.Command
           | other -> failwithf "expected Sunsoft, got %A" other))
      ("Mapper.Mmc5.PrgRamBank", // $5113 の 7 bit
       0x7F,
       (fun v ->
           let m = Mmc5({ Mapper5.initial with PrgRamBank = v }, Mmc5Runtime(), Mmc5Irq())

           match SaveState.mapperFromDto (SaveState.mapperToDto m) with
           | Mmc5(s, _, _) -> s.PrgRamBank
           | other -> failwithf "expected Mmc5, got %A" other))
      ("Mapper.Uxrom.PrgBank", // byte 幅
       0xFF,
       (fun v ->
           match SaveState.mapperFromDto (SaveState.mapperToDto (Uxrom { Mapper2.initial with PrgBank = v })) with
           | Uxrom s -> s.PrgBank
           | other -> failwithf "expected Uxrom, got %A" other)) ]

[<Fact>]
let ``スカラーは復元で幅に落ちる（負を入れる・マスクを外したら赤）`` () =
    let bad =
        [ for (label, mask, restore) in scalarFields do
              let got = restore -1

              if got <> mask then
                  yield $"{label} = {got}（{mask} のはず）" ]

    scalarFields.Length |> should equal 6

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"復元で幅に落ちていないスカラーが {bad.Length} 件: {names}"

[<Fact>]
let ``幅ぴったりのスカラーは復元で素通しする（マスクを狭めたら赤）`` () =
    let bad =
        [ for (label, mask, restore) in scalarFields do
              let got = restore mask

              if got <> mask then
                  yield $"{label} = {got}（{mask} のはず）" ]

    scalarFields.Length |> should equal 6

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"合法な上限が復元で書き換わったスカラーが {bad.Length} 件: {names}"

[<Fact>]
let ``NROM の machine に MMC3 の DTO を通しても NROM のまま復元される（Kind は ROM から導出）`` () =
    let m = synthMachine [||]
    let d = SaveState.toDto m

    let evil =
        { d with
            Mapper = { d.Mapper with Kind = KindMmc3 } }

    match SaveState.applyDto m evil with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Nrom -> ()
        | other -> failwithf "MMC3 の DTO で mapper が %A になった（ROM は NROM）" other

[<Fact>]
let ``存在しない Kind の DTO を通しても ROM のマッパーで復元される（Kind 999）`` () =
    // 999 はどの Kind でもないが、Error にはならない
    let m = synthMachine [||]
    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with Kind = 999 } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Nrom -> ()
        | other -> failwithf "Kind 999 で mapper が %A になった（ROM は NROM）" other

[<Fact>]
let ``MMC3 の machine に NROM の DTO を通しても MMC3 のまま復元される（逆向き）`` () =
    // ROM が NROM だと、既定の Nrom へ落ちただけでも緑になる。MMC3 なら、落ちたら赤になる
    let m = synthMachineMmc3 ()
    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with Kind = KindNrom } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Mmc3 _ -> ()
        | other -> failwithf "NROM の DTO で mapper が %A になった（ROM は MMC3）" other

[<Fact>]
let ``MMC3 の machine に存在しない Kind を通しても MMC3 のまま復元される（Kind 999・逆向き）`` () =
    let m = synthMachineMmc3 ()
    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with Kind = 999 } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Mmc3 _ -> ()
        | other -> failwithf "Kind 999 で mapper が %A になった（ROM は MMC3）" other

[<Fact>]
let ``Bandai FCG-2(sub4) の machine に別 Variant の DTO を通しても Fcg12 のまま復元される`` () =
    // 153 の試験だけだと、BandaiVariant を 2 に決め打ちしても緑になる
    let m =
        NesMachine.fromCartridge (synthCart [||]) (Bandai(BandaiFcg.initialFcg12, BandaiFcgIrq(), SerialEeprom(C24C02)))

    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with BandaiVariant = 2 } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Bandai(s, _, _) -> s.Variant |> should equal BandaiFcg.Fcg12
        | other -> failwithf "Bandai でなくなった: %A" other

[<Fact>]
let ``Bandai 153 の machine に別 Variant の DTO を通しても 153 のまま復元される`` () =
    // DTO の Variant を使うと 153 が sub5 に化けて、PRG の後半 256KB に届かない
    let m =
        NesMachine.fromCartridge (synthCart [||]) (Bandai(BandaiFcg.initial153, BandaiFcgIrq(), SerialEeprom(C24C02)))

    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with BandaiVariant = 0 } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Bandai(s, _, _) -> s.Variant |> should equal BandaiFcg.Lz93d50Sram
        | other -> failwithf "Bandai でなくなった: %A" other

[<Fact>]
let ``Bandai 159 の machine に別 Variant の DTO を通しても 24C01 のまま復元される`` () =
    // EEPROM の島は variant から作り直す。24C02 に戻ると、読み込んだ瞬間に止まる
    let m =
        NesMachine.fromCartridge (synthCart [||]) (Bandai(BandaiFcg.initial159, BandaiFcgIrq(), SerialEeprom(X24C01)))

    let d = SaveState.toDto m

    match
        SaveState.applyDto
            m
            { d with
                Mapper = { d.Mapper with BandaiVariant = 0 } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Bandai(s, _, eeprom) ->
            s.Variant |> should equal BandaiFcg.Lz93d50C01
            eeprom.Chip |> should equal X24C01
        | other -> failwithf "Bandai でなくなった: %A" other

/// 壊れた ChrBanks の DTO を通したあとの ChrBanks
let private chrBanksAfterRestore (machine: NesMachine) (bad: int[]) : int[] =
    let d = SaveState.toDto machine

    match SaveState.applyDto machine { d with ChrBanks = bad } with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded -> (SaveState.toDto loaded).ChrBanks

/// 長さの 2 つは 8 個ぶんの Array.blit を、値の 2 つは PpuBus.chrIndex の添字（% は符号を残す）を狙う
let private brokenChrBanks: (string * int[]) list =
    [ ("長さ 0", [||])
      ("長さ 4", Array.zeroCreate 4)
      ("負 (-1024)", Array.create 8 -1024)
      ("過大 (0x100000)", Array.create 8 0x100000) ]

[<Fact>]
let ``壊れた ChrBanks の DTO を通しても NROM 機の CHR オフセットは変わらない`` () =
    let m = synthMachine [||]
    let expected = (SaveState.toDto m).ChrBanks

    let bad =
        [ for (label, v) in brokenChrBanks do
              let got = chrBanksAfterRestore m v

              if got <> expected then
                  yield $"{label} -> {got}（{expected} のはず）" ]

    brokenChrBanks.Length |> should equal 4

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"導出されていない ChrBanks が {bad.Length} 件: {names}"

[<Fact>]
let ``壊れた ChrBanks の DTO を通しても MMC3 機の CHR オフセットは変わらない`` () =
    // NROM の ChrBanks は i * 0x400 で動かないので、決め打ちでも緑になる。MMC3 は動く
    let m = synthMachineMmc3 ()
    let expected = (SaveState.toDto m).ChrBanks

    let bad =
        [ for (label, v) in brokenChrBanks do
              let got = chrBanksAfterRestore m v

              if got <> expected then
                  yield $"{label} -> {got}（{expected} のはず）" ]

    brokenChrBanks.Length |> should equal 4

    if not (List.isEmpty bad) then
        let names = String.concat " / " bad
        failwith $"導出されていない ChrBanks が {bad.Length} 件: {names}"

[<Fact>]
let ``ChrBanks は復元後のマッパーから導出する（fresh のマッパーでは赤）`` () =
    // machine と DTO で banking を変え、復元後の値が fresh のままでないことを見る。
    // 期待値を chrBankOffsetsInto で作ると実装と同じ関数になる。値が正しいかは applyDto→toDto の往復の試験で見る
    let m = synthMachineMmc3 ()
    let d = SaveState.toDto m
    let freshBanks = d.ChrBanks

    let other =
        { mmc3NonTrivial with
            Banks = [| 7uy; 5uy; 3uy; 1uy; 6uy; 4uy; 2uy; 0uy |] }

    match
        SaveState.applyDto
            m
            { d with
                Mapper = SaveState.mapperToDto (Mmc3 other) }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded ->
        let got = (SaveState.toDto loaded).ChrBanks

        if got = freshBanks then
            failwith $"復元後の ChrBanks が fresh のまま（{got}）。DTO の banking が効いていない"

[<Fact>]
let ``MMC1 の非零状態は mapperToDto→mapperFromDto で往復する`` () =
    let m =
        Mmc1
            { ShiftReg = 0x13uy
              ShiftCount = 4
              Control = 0x1Euy
              ChrBank0 = 0x0Auy
              ChrBank1 = 0x15uy
              PrgBank = 0x03uy
              // 命令の中だけで生きる値なので DTO に載らない
              IgnoreNextWrite = false }

    SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``MMC3 Banks は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let banks = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]

    let m =
        Mmc3
            { BankSelect = 0x00uy
              Banks = banks
              Mirror = Vertical
              PrgRamProtect = 0uy }

    let dto = SaveState.mapperToDto m
    banks.[0] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Mmc3 s -> s.Banks.[0] |> should equal 0uy
    | other -> failwith $"MMC3 でない: {other}"

[<Fact>]
let ``NAMCOT-3446 の banking は mapperToDto→mapperFromDto で往復する`` () =
    let m =
        Namcot76
            { BankSelect = 0x06uy
              Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |] }

    SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``NAMCOT-3446 Banks は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let banks = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]
    let m = Namcot76 { BankSelect = 0x02uy; Banks = banks }
    let dto = SaveState.mapperToDto m
    banks.[6] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Namcot76 s -> s.Banks.[6] |> should equal 6uy
    | other -> failwith $"NAMCOT-3446 でない: {other}"

[<Fact>]
let ``Namcot108 の banking は mapperToDto→mapperFromDto で往復する`` () =
    let m =
        Namcot108
            { BankSelect = 0x05uy
              Banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |] }

    SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``SUNSOFT-4 の banking は mapperToDto→mapperFromDto で往復する`` () =
    let m =
        Sunsoft4
            { Chr = [| 1uy; 2uy; 3uy; 4uy |]
              Nt = [| 0x85uy; 0x86uy |]
              PrgBank = 0x03uy
              Mirror = 0x02uy
              UseChrNt = true
              PrgRam = true }

    SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``SUNSOFT-4 Chr/Nt は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0uy; 1uy; 2uy; 3uy |]
    let m = Sunsoft4 { Mapper68.initial with Chr = chr }
    let dto = SaveState.mapperToDto m
    chr.[2] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Sunsoft4 s -> s.Chr.[2] |> should equal 2uy
    | other -> failwith $"SUNSOFT-4 でない: {other}"

[<Fact>]
let ``Namcot3425(95) の banking は mapperToDto→mapperFromDto で往復する`` () =
    // ミラーは Banks から決まるので、R0・R1 の bit5 も入れて往復させる
    let m =
        Namcot3425
            { BankSelect = 0x03uy
              Banks = [| 0x20uy; 0x00uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |] } // R0 bit5=1 / R1 bit5=0（水平反転ミラー）

    SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``Namco163 の banking は mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、State だけを比べる
    let st: Namco163.State =
        { Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Nt = [| 0xE0uy; 0xE1uy; 0x10uy; 0x11uy |]
          Prg = [| 3uy; 5uy; 7uy |] }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Namco163(st, Namco163Irq(), Namco163Audio()))) with
    | Namco163(s, _, _) -> s |> should equal st
    | other -> failwith $"Namco163 でない: {other}"

[<Fact>]
let ``Namco163 は banking + 15bit cycle-IRQ 島を mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let irq = Namco163Irq()
    irq.SetCounterLow 0x34uy
    irq.SetCounterHigh 0x92uy // enable(bit7) + 上位0x12 → counter=0x1234
    irq.TickCpuCycle() // counter を非初期値に進める（0x1235）

    let st: Namco163.State =
        { Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Nt = [| 0xE0uy; 0xE1uy; 0x10uy; 0x11uy |]
          Prg = [| 3uy; 5uy; 7uy |] }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Namco163(st, irq, Namco163Audio()))) with
    | Namco163(s, irq', _) ->
        s |> should equal st
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwith $"Namco163 でない: {other}"

[<Fact>]
let ``Namco163 は内蔵 wavetable 音源島を mapperToDto→mapperFromDto で往復する（mid-update）`` () =
    let audio = Namco163Audio()
    // 波形とレジスタを書く
    audio.SetAddr 0x80uy // addr=$00 + auto-inc

    for k in 0..31 do
        audio.WriteData(byte ((((2 * k + 1) &&& 0xF) <<< 4) ||| ((2 * k) &&& 0xF))) // 波形

    audio.SetAddr 0xFCuy // addr=$7C（no auto-inc）… ch8 の freqHi/len
    audio.WriteData 0xC1uy // ch8: freq=0x10000, len=64
    audio.SetAddr 0xFFuy // addr=$7F
    audio.WriteData 0x01uy // vol=1, count=1

    for _ in 1..40 do
        audio.TickCpuCycle() // mid-update（位相を進める）

    let irq = Namco163Irq()

    let st: Namco163.State =
        { Chr = Array.zeroCreate 8
          Nt = Array.zeroCreate 4
          Prg = Array.zeroCreate 3 }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Namco163(st, irq, audio))) with
    | Namco163(_, _, audio') -> audio'.FullSnapshot() |> should equal (audio.FullSnapshot())
    | other -> failwith $"Namco163 でない: {other}"

[<Fact>]
let ``Namco163 banking は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]

    let m =
        Namco163(
            { Chr = chr
              Nt = Array.zeroCreate 4
              Prg = Array.zeroCreate 3 },
            Namco163Irq(),
            Namco163Audio()
        )

    let dto = SaveState.mapperToDto m
    chr.[6] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Namco163(s, _, _) -> s.Chr.[6] |> should equal 6uy
    | other -> failwith $"Namco163 でない: {other}"

[<Fact>]
let ``Sunsoft FME-7 の banking は mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、State だけを比べる
    let st: Fme7.State =
        { Command = 0x0B
          Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Prg = [| 3uy; 5uy; 7uy |]
          WorkRam = 0xC5uy // RAM モード + enable + bank5
          Mirror = 2 } // ScreenA

    match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft(st, Fme7Irq(), Fme75BAudio()))) with
    | Sunsoft(s, _, _) -> s |> should equal st
    | other -> failwith $"Sunsoft でない: {other}"

[<Fact>]
let ``Sunsoft FME-7 は banking + 16bit down cycle-IRQ 島を mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let irq = Fme7Irq()
    irq.SetCounterLo 0x34uy
    irq.SetCounterHi 0x12uy // counter=0x1234
    irq.SetControl 0x81uy // counterEnabled(bit7) + irqEnabled(bit0)
    irq.TickCpuCycle() // counter を非初期値に進める（0x1233）

    let st: Fme7.State =
        { Command = 0x0D
          Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Prg = [| 3uy; 5uy; 7uy |]
          WorkRam = 0x05uy // ROM モード（bit6=0）+ bank5
          Mirror = 1 } // Horizontal

    match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft(st, irq, Fme75BAudio()))) with
    | Sunsoft(s, irq', _) ->
        s |> should equal st
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwith $"Sunsoft でない: {other}"

[<Fact>]
let ``Sunsoft FME-7 banking は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]

    let m =
        Sunsoft(
            { Command = 0
              Chr = chr
              Prg = Array.zeroCreate 3
              WorkRam = 0uy
              Mirror = 0 },
            Fme7Irq(),
            Fme75BAudio()
        )

    let dto = SaveState.mapperToDto m
    chr.[6] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Sunsoft(s, _, _) -> s.Chr.[6] |> should equal 6uy
    | other -> failwith $"Sunsoft でない: {other}"

[<Fact>]
let ``Irem H3001 は banking + 16bit down cycle-IRQ 島を mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let irq = IremH3001Irq()
    irq.SetReloadHi 0x12uy
    irq.SetReloadLo 0x34uy // reload=0x1234
    irq.ReloadCounter() // counter=0x1234
    irq.SetEnable 0x80uy // enabled
    irq.TickCpuCycle() // counter を進める（0x1233）。0 に届かないので enabled のまま

    let st: Mapper65.State =
        { Prg = [| 3uy; 5uy; 7uy |]
          Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Mirror = 1 } // Horizontal

    match SaveState.mapperFromDto (SaveState.mapperToDto (Irem(st, irq))) with
    | Irem(s, irq') ->
        s |> should equal st
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwith $"Irem でない: {other}"

[<Fact>]
let ``Irem H3001 banking は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]

    let m =
        Irem(
            { Prg = Array.zeroCreate 3
              Chr = chr
              Mirror = 0 },
            IremH3001Irq()
        )

    let dto = SaveState.mapperToDto m
    chr.[6] <- 0xFFuy

    match SaveState.mapperFromDto dto with
    | Irem(s, _) -> s.Chr.[6] |> should equal 6uy
    | other -> failwith $"Irem でない: {other}"

[<Fact>]
let ``Sunsoft FME-7 は 5B 内蔵音源島を mapperToDto→mapperFromDto で往復する（mid-tick）`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let audio = Fme75BAudio()
    audio.Write(0xC000us, 7uy) // R7 select
    audio.Write(0xE000us, 0x3Euy) // mixer: tone A のみ enable
    audio.Write(0xC000us, 8uy) // R8 select
    audio.Write(0xE000us, 0x0Cuy) // ch A volume=12
    audio.Write(0xC000us, 0uy) // R0 select
    audio.Write(0xE000us, 5uy) // ch A period lo=5

    for _ in 1..37 do
        audio.TickCpuCycle() // mid-tick で prescaler/tones を非初期値へ進める

    let st: Fme7.State =
        { Command = 0x0B
          Chr = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
          Prg = [| 3uy; 5uy; 7uy |]
          WorkRam = 0xC5uy
          Mirror = 2 }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Sunsoft(st, Fme7Irq(), audio))) with
    | Sunsoft(_, _, audio') ->
        audio'.FullSnapshot() |> should equal (audio.FullSnapshot())
        audio'.Level |> should equal audio.Level
    | other -> failwith $"Sunsoft でない: {other}"

[<Fact>]
let ``VRC7 の banking は mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、State だけを比べる
    let st: Vrc7.State =
        { Prg0 = 3
          Prg1 = 5
          Prg2 = 7
          Chr = [| 1; 2; 3; 4; 5; 6; 7; 8 |]
          Mirror = SingleScreenUpper
          PrgRamEnable = true }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Vrc7(st, Vrc7.variantFor7 85, VrcIrq(), Vrc7Audio()))) with
    | Vrc7(s, _, _, _) -> s |> should equal st
    | other -> failwithf "expected Vrc7, got %A" other

[<Fact>]
let ``VRC7 は banking + 共有 VrcIrq 島を mapperToDto→mapperFromDto で往復する`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let irq = VrcIrq()
    irq.SetLatch 0x80uy
    irq.SetControl 0x02uy // enable → counter=latch=0x80
    irq.TickCpuCycle() // scanline mode なので、prescaler だけが進む

    let st: Vrc7.State =
        { Prg0 = 1
          Prg1 = 2
          Prg2 = 3
          Chr = [| 8; 7; 6; 5; 4; 3; 2; 1 |]
          Mirror = Horizontal
          PrgRamEnable = false }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Vrc7(st, Vrc7.variantFor7 85, irq, Vrc7Audio()))) with
    | Vrc7(s, _, irq', _) ->
        s |> should equal st
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Vrc7, got %A" other

[<Fact>]
let ``VRC7 Chr は mapperToDto が Array.copy する（元配列変更に非依存）`` () =
    let chr = [| 0; 1; 2; 3; 4; 5; 6; 7 |]

    let m =
        Vrc7(
            { Prg0 = 0
              Prg1 = 0
              Prg2 = 0
              Chr = chr
              Mirror = Vertical
              PrgRamEnable = false },
            Vrc7.variantFor7 85,
            VrcIrq(),
            Vrc7Audio()
        )

    let dto = SaveState.mapperToDto m
    chr.[6] <- 0xFF

    match SaveState.mapperFromDto dto with
    | Vrc7(s, _, _, _) -> s.Chr.[6] |> should equal 6
    | other -> failwithf "expected Vrc7, got %A" other

[<Fact>]
let ``VRC7 は OPLL 音源島を mapperToDto→mapperFromDto で往復する（mid-tick）`` () =
    // 島は参照で比べる型なので、snapshot で比べる
    let audio = Vrc7Audio()
    audio.SetAddr 0x30uy // ch0 inst/vol
    audio.WriteData 0x13uy // inst1 vol3
    audio.SetAddr 0x10uy
    audio.WriteData 0x55uy // fnum lo
    audio.SetAddr 0x20uy
    audio.WriteData 0x19uy // key-on + block + fnum hi

    for _ in 1 .. (72 * 20) do
        audio.TickCpuCycle() // mid-attack で位相/エンベロープを進める

    let st: Vrc7.State =
        { Prg0 = 0
          Prg1 = 0
          Prg2 = 0
          Chr = Array.zeroCreate 8
          Mirror = Vertical
          PrgRamEnable = false }

    match SaveState.mapperFromDto (SaveState.mapperToDto (Vrc7(st, Vrc7.variantFor7 85, VrcIrq(), audio))) with
    | Vrc7(_, _, _, audio') -> audio'.FullSnapshot() |> should equal (audio.FullSnapshot())
    | other -> failwithf "expected Vrc7, got %A" other

[<Fact>]
let ``mirrorToInt→intToMirror は全 4 種を往復する`` () =
    for m in [ Horizontal; Vertical; SingleScreenLower; SingleScreenUpper ] do
        intToMirror (mirrorToInt m) |> should equal m

/// 合成 MMC5 カート（PRG 64KB/CHR 32KB/PrgRam 64KB）。step はしない
let private mmc5Cart () : Cartridge =
    { Header =
        { Mapper = 5
          PrgBanks = 4
          ChrBanks = 4
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = Array.zeroCreate (16384 * 4)
      ChrRom = Array.zeroCreate (8192 * 4)
      PrgRam = Array.zeroCreate 65536 }

/// 全部の欄を初めの値から動かした MMC5
let private mkNonTrivialMmc5Islands () =
    let state: Mapper5.State =
        { PrgMode = 2
          ChrMode = 1
          ExRamMode = 1
          PrgRamBank = 3
          PrgBanks = [| 0x81uy; 0x05uy; 0x03uy; 0xFFuy |]
          ChrBanks = [| 1; 2; 3; 4; 5; 6; 7; 8 |]
          ChrBgBanks = [| 9; 10; 11; 12 |]
          ChrBgLast = true
          ChrUpper = 2
          NtMapping = 0xE4uy
          FillTile = 0x30uy
          FillAttr = 2uy
          RamProtect1 = 2uy
          RamProtect2 = 1uy }

    let rt = Mmc5Runtime()
    rt.WriteExRam(0, 0xABuy)
    rt.WriteExRam(1023, 0xEFuy)
    rt.SetMultiplicand 0x12uy
    rt.SetMultiplier 0x34uy

    let irq = Mmc5Irq()
    irq.SetCompare 120uy
    irq.SetEnable 0x80uy
    irq.ClockScanline 120 // pending=true

    Mmc5(state, rt, irq)

[<Fact>]
let ``MMC5 は toDto→applyDto→toDto で全 MMC5 field を往復する（合成 machine・ROM 不要）`` () =
    let src = NesMachine.fromCartridge (mmc5Cart ()) (mkNonTrivialMmc5Islands ())

    let dto =
        { SaveState.toDto src with
            RomName = "" }

    let fresh =
        NesMachine.fromCartridge (mmc5Cart ()) (Mmc5(Mapper5.initial, Mmc5Runtime(), Mmc5Irq()))

    match SaveState.applyDto fresh dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        let re = SaveState.toDto loaded
        Assert.Equal<byte[]>(SaveState.serialize dto, SaveState.serialize re)

[<Fact>]
let ``MMC5 applyDto は fresh 機の島（rt/irq）を carry する（新島でない・OnScanline/ExRamBuffer closure 温存）`` () =
    // 新しい島に差し替えると、Bus.create がつないだ OnScanline と ExRamBuffer が古い島を指したままになる
    let src = NesMachine.fromCartridge (mmc5Cart ()) (mkNonTrivialMmc5Islands ())

    let dto =
        { SaveState.toDto src with
            RomName = "" }

    let fresh =
        NesMachine.fromCartridge (mmc5Cart ()) (Mmc5(Mapper5.initial, Mmc5Runtime(), Mmc5Irq()))

    let freshRt, freshIrq =
        match NesMachine.mapper fresh with
        | Mmc5(_, rt, irq) -> rt, irq
        | other -> failwithf "expected Mmc5, got %A" other

    match SaveState.applyDto fresh dto with
    | Error e -> failwith $"applyDto 失敗: {e}"
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | Mmc5(s, rt, irq) ->
            System.Object.ReferenceEquals(rt, freshRt) |> should equal true
            System.Object.ReferenceEquals(irq, freshIrq) |> should equal true
            rt.ReadExRam 0 |> should equal 0xABuy
            rt.MultA |> should equal 0x12uy

            irq.FullSnapshot()
            |> should
                equal
                { Compare = 120
                  Enabled = true
                  Pending = true }
            // initial の PrgMode は 3
            s.PrgMode |> should equal 2
        | other -> failwithf "expected Mmc5, got %A" other

// Oam が 256 バイトより短いと、rebuildOamIndex が範囲の外を引いて、描画の途中で落ちる

/// Oam を差し替えた DTO を通し、復元後の Oam を返す。
let private oamAfterRestore (machine: NesMachine) (bad: byte[]) : byte[] =
    let d = SaveState.toDto machine

    match
        SaveState.applyDto
            machine
            { d with
                Ppu = { d.Ppu with Oam = bad } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded -> (NesMachine.ppu loaded).Oam

[<Fact>]
let ``短い Oam の DTO を通しても復元後は 256 バイトになる`` () =
    let got = oamAfterRestore (synthMachine [||]) [| 1uy; 2uy; 3uy |]
    got.Length |> should equal 256
    // 在るぶんは残り、足りないぶんは 0
    got.[0] |> should equal 1uy
    got.[2] |> should equal 3uy
    got.[3] |> should equal 0uy
    got.[255] |> should equal 0uy

[<Fact>]
let ``空の Oam の DTO を通しても復元後は 256 バイトの 0 になる`` () =
    let got = oamAfterRestore (synthMachine [||]) [||]
    got.Length |> should equal 256
    got |> Array.forall (fun b -> b = 0uy) |> should equal true

[<Fact>]
let ``長い Oam の DTO を通しても復元後は 256 バイトに切り詰められる`` () =
    let got = oamAfterRestore (synthMachine [||]) (Array.create 300 0xABuy)
    got.Length |> should equal 256
    got.[255] |> should equal 0xABuy

// 背景の描画は、表示オフでも毎ライン BgLine の 0〜255 に書く

let private bgLineAfterRestore (machine: NesMachine) (bad: byte[]) : NesMachine =
    let d = SaveState.toDto machine

    match
        SaveState.applyDto
            machine
            { d with
                Ppu = { d.Ppu with BgLine = bad } }
    with
    | Error e -> failwith $"applyDto が Error を返した: {e}"
    | Ok loaded -> loaded

[<Theory>]
[<InlineData(0)>]
[<InlineData(3)>]
[<InlineData(300)>]
let ``長さの違う BgLine の DTO を通しても復元後は 256 バイトになる`` (n: int) =
    let loaded = bgLineAfterRestore (synthMachine [||]) (Array.create n 1uy)
    (NesMachine.ppu loaded).BgLine.Length |> should equal 256

[<Fact>]
let ``短い BgLine の DTO を通したあと 1 コマ以上 走らせても落ちない`` () =
    let mutable m = bgLineAfterRestore (synthMachine [||]) [| 1uy; 2uy; 3uy |]
    let frame0 = (NesMachine.ppu m).FrameCount
    let mutable steps = 0

    while (NesMachine.ppu m).FrameCount < frame0 + 2UL do
        steps <- steps + 1

        if steps > 100_000 then
            failwith "2 コマ進まない"

        match NesMachine.step m with
        | Ok next -> m <- next
        | Error e -> failwithf "step が Error: %A" e
