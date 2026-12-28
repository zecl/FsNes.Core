module FsNes.Core.Tests.Unit.Emulator.NsfTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Emulator

let private put16 (b: byte[]) (i: int) (v: int) =
    b.[i] <- byte v
    b.[i + 1] <- byte (v >>> 8)

let private putText (b: byte[]) (i: int) (s: string) =
    s |> Seq.iteri (fun k c -> b.[i + k] <- byte c)

let private nsf (songs: int) (start: int) (load: int) (speed: int) (banks: byte[]) (body: byte[]) =
    let h = Array.zeroCreate<byte> 0x80
    putText h 0 "NESM"
    h.[4] <- 0x1Auy
    h.[5] <- 1uy
    h.[6] <- byte songs
    h.[7] <- byte start
    put16 h 0x08 load
    put16 h 0x0A load
    put16 h 0x0C (load + 3)
    putText h 0x0E "Title"
    putText h 0x2E "Artist"
    putText h 0x4E "2026 Someone"
    put16 h 0x6E speed
    Array.blit banks 0 h 0x70 8
    h.[0x7B] <- 0x05uy
    Array.append h body

/// INIT: STA $00 / RTS、PLAY: INC $01 / RTS
let private program = [| 0x85uy; 0x00uy; 0x60uy; 0xE6uy; 0x01uy; 0x60uy |]

let private noBanks = Array.zeroCreate<byte> 8

let private load data =
    match NsfPlayer.Load data with
    | Ok p -> p
    | Error e -> failwithf "%A" e

[<Fact>]
let ``ヘッダーから番地・曲数・文字列・バンク・拡張音源を読む`` () =
    let banks = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]

    match Nsf.parseHeader (nsf 12 3 0x8123 10000 banks program) with
    | Error e -> failwithf "%A" e
    | Ok h ->
        (h.SongCount, h.StartingSong) |> should equal (12, 3)

        (h.LoadAddress, h.InitAddress, h.PlayAddress)
        |> should equal (0x8123, 0x8123, 0x8126)

        (h.Title, h.Artist, h.Copyright)
        |> should equal ("Title", "Artist", "2026 Someone")

        h.NtscSpeedMicros |> should equal 10000
        h.InitialBanks |> should equal banks
        h.ExpansionFlags |> should equal 0x05uy

[<Fact>]
let ``頭の印が違えば断る`` () =
    let data = nsf 1 1 0x8000 0 noBanks program
    data.[3] <- byte 'X'

    Nsf.parseHeader data
    |> should equal (Error NsfBadMagic: Result<NsfHeader, NsfError>)

[<Fact>]
let ``間隔が 0 なら 16639µs にする`` () =
    match Nsf.parseHeader (nsf 1 1 0x8000 0 noBanks program) with
    | Ok h -> h.NtscSpeedMicros |> should equal 16639
    | Error e -> failwithf "%A" e

[<Fact>]
let ``切り替えないときは読み込み番地から置く`` () =
    let p = load (nsf 1 1 0x8100 0 noBanks program)
    NesMachine.peek p.Machine 0x8100us |> should equal 0x85uy
    NesMachine.peek p.Machine 0x80FFus |> should equal 0uy

[<Fact>]
let ``$5FF8 に書くと $8000 からそのページが読める`` () =
    let page n =
        Array.init 0x1000 (fun i ->
            if n = 0 && i < program.Length then
                program.[i]
            else
                byte (0x10 + n))

    let body = Array.concat [ page 0; page 1; page 2 ]
    let p = load (nsf 1 1 0x8000 0 [| 0uy; 1uy; 2uy; 0uy; 0uy; 0uy; 0uy; 0uy |] body)
    NesMachine.peek p.Machine 0x9000us |> should equal 0x11uy
    NesMachine.write p.Machine 0x5FF8us 2uy
    NesMachine.peek p.Machine 0x8000us |> should equal 0x12uy
    NesMachine.peek p.Machine 0x8FFFus |> should equal 0x12uy

[<Fact>]
let ``切り替えるときはページの中のずれだけ前を空ける`` () =
    let body = Array.append program (Array.create 0x20 0xAAuy)
    let p = load (nsf 1 1 0x8123 0 [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 1uy |] body)
    NesMachine.peek p.Machine 0x8123us |> should equal 0x85uy
    NesMachine.peek p.Machine 0x8122us |> should equal 0uy

[<Fact>]
let ``INIT には 0 から数えた曲番号が渡る`` () =
    let p = load (nsf 3 2 0x8000 0 noBanks program)
    p.Song |> should equal 1
    NesMachine.peek p.Machine 0x0000us |> should equal 1uy
    p.SelectSong 2
    NesMachine.peek p.Machine 0x0000us |> should equal 2uy

[<Fact>]
let ``曲を選び直すと RAM を 0 に戻す`` () =
    let p = load (nsf 3 1 0x8000 0 noBanks program)
    p.RunCycles 100_000.0
    NesMachine.peek p.Machine 0x0001us |> should not' (equal 0uy)
    p.SelectSong 1
    NesMachine.peek p.Machine 0x0001us |> should equal 0uy

[<Fact>]
let ``PLAY はヘッダーの間隔で呼ばれる`` () =
    let p = load (nsf 1 1 0x8000 10000 noBanks program)
    p.RunCycles 1_789_773.0
    p.PlayCalls |> should equal 100
    NesMachine.peek p.Machine 0x0001us |> should equal 100uy

[<Fact>]
let ``バンクとつないだ音源はステートの保存と読み込みで戻る`` () =
    let banks = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 9uy |]

    match
        SaveState.mapperFromDto (
            SaveState.mapperToDto (
                FsNes.Core.Mapper.Nsf
                    { Banks = banks
                      Chips = FsNes.Core.Mapper.MapperNsf.chipsFor 0x21uy }
            )
        )
    with
    | FsNes.Core.Mapper.Nsf s ->
        s.Banks |> should equal banks
        FsNes.Core.Mapper.MapperNsf.flagsOf s.Chips |> should equal 0x21uy
    | other -> failwithf "%A" other

[<Fact>]
let ``INIT と PLAY は RTS で戻り先に着いて終わる`` () =
    let p = load (nsf 1 1 0x8000 0 noBanks program)
    (NesMachine.cpu p.Machine).PC |> should equal 0x4100us
    p.RunCycles 100_000.0
    (NesMachine.cpu p.Machine).PC |> should equal 0x4100us

/// $8000 で INIT の本体へ跳ぶ。PLAY（$8003）は RTS だけ
let private withInit (init: byte[]) =
    Array.concat [ [| 0x4Cuy; 0x06uy; 0x80uy; 0x60uy; 0uy; 0uy |]; init; [| 0x60uy |] ]

let private withChips (flags: byte) (data: byte[]) =
    let d = Array.copy data
    d.[0x7B] <- flags
    d

let private expansionLevels (p: NsfPlayer) =
    [ for _ in 1..40 do
          p.RunCycles 50.0
          FsNes.Core.Mapper.Mapper.expansionLevel (NesMachine.mapper p.Machine) (NesMachine.cartridge p.Machine) ]

/// LDA #v / STA addr を並べる
let private stores (pairs: (int * byte) list) =
    pairs
    |> List.collect (fun (addr, v) -> [ 0xA9uy; v; 0x8Duy; byte addr; byte (addr >>> 8) ])
    |> Array.ofList

[<Fact>]
let ``VRC6 のフラグがあれば $9000 と $9002 が VRC6 に届く`` () =
    let init = stores [ 0x9000, 0x8Fuy; 0x9002, 0x80uy ]
    let data = nsf 1 1 0x8000 0 noBanks (withInit init)

    expansionLevels (load (withChips 0x01uy data))
    |> List.max
    |> should equal (15 * FsNes.Core.Mapper.ExpansionVolume.Vrc6)

    expansionLevels (load (withChips 0x00uy data)) |> List.max |> should equal 0

[<Fact>]
let ``5B のフラグがあれば $C000 と $E000 が 5B に届く`` () =
    let init = stores [ 0xC000, 0x07uy; 0xE000, 0x3Euy; 0xC000, 0x08uy; 0xE000, 0x0Fuy ]
    let data = nsf 1 1 0x8000 0 noBanks (withInit init)

    // 音量 15 の 1 音は 177
    expansionLevels (load (withChips 0x20uy data))
    |> List.max
    |> should equal (177 * FsNes.Core.Mapper.ExpansionVolume.Sunsoft5B)

    expansionLevels (load (withChips 0x00uy data)) |> List.max |> should equal 0

[<Fact>]
let ``N163 のフラグがあれば $F800 で選んだ音の RAM を $4800 で読み書きできる`` () =
    // ... / LDA $4800 / STA $00
    let init =
        Array.append
            (stores [ 0xF800, 0x00uy; 0x4800, 0x5Auy; 0xF800, 0x00uy ])
            [| 0xADuy; 0x00uy; 0x48uy; 0x85uy; 0x00uy |]

    let data = nsf 1 1 0x8000 0 noBanks (withInit init)

    NesMachine.peek (load (withChips 0x10uy data)).Machine 0x0000us
    |> should equal 0x5Auy

    NesMachine.peek (load (withChips 0x00uy data)).Machine 0x0000us
    |> should equal 0x48uy

[<Fact>]
let ``NSF の N163 は submapper が分からないときの大きさで鳴る`` () =
    // 1 音だけ・音量 15。波形は 0 のままなので (0 - 8) * 15 = -120
    let init = stores [ 0xF800, 0x7Fuy; 0x4800, 0x0Fuy ]
    let data = nsf 1 1 0x8000 0 noBanks (withInit init)

    expansionLevels (load (withChips 0x10uy data))
    |> List.min
    |> should equal (-120 * FsNes.Core.Mapper.ExpansionVolume.namco163 None)

[<Fact>]
let ``VRC7 のフラグがあれば $9010 と $9030 が VRC7 に届く`` () =
    // 音色 1・F 番号の下位・音量 0・キーオン
    let init =
        stores
            [ 0x9010, 0x10uy
              0x9030, 0xFFuy
              0x9010, 0x30uy
              0x9030, 0x10uy
              0x9010, 0x20uy
              0x9030, 0x1Fuy ]

    let data = nsf 1 1 0x8000 0 noBanks (withInit init)
    let p = load (withChips 0x02uy data)
    p.RunCycles 20_000.0
    let levels = expansionLevels p
    levels |> List.exists (fun l -> l <> 0) |> should equal true

    levels
    |> List.forall (fun l -> l % FsNes.Core.Mapper.ExpansionVolume.Vrc7 = 0)
    |> should equal true

    expansionLevels (load (withChips 0x00uy data)) |> List.max |> should equal 0

[<Fact>]
let ``NesEmulator で開いた NSF は 1 コマに PLAY を 1 回ずつ呼ぶ`` () =
    match NesEmulator.LoadNsf(nsf 1 1 0x8000 0 noBanks program) with
    | Error e -> failwithf "%A" e
    | Ok emu ->
        let frames = 600

        for _ in 1..frames do
            (emu :> FsNes.Core.IEmulator).RunFrame()

        let p = Option.get emu.Nsf
        p.PlayCalls |> should equal 601
        NesMachine.peek emu.Machine 0x0001us |> should equal (byte 601)
        (emu :> FsNes.Core.IEmulator).DrainAudio().Length |> should be (greaterThan 0)

let private loadEmu data =
    match NesEmulator.LoadNsf data with
    | Ok emu -> emu
    | Error e -> failwithf "%A" e

[<Fact>]
let ``NSF のセーブはバイト列で書いて読み戻せる`` () =
    let emu = loadEmu (nsf 1 1 0x8000 0 noBanks program)
    let e = emu :> FsNes.Core.IEmulator
    let st = emu :> FsNes.Core.ISaveState

    for _ in 1..10 do
        e.RunFrame()

    let saved = st.SaveState()

    for _ in 1..60 do
        e.RunFrame()

    st.LoadState saved
    st.SaveState() |> should equal saved

[<Fact>]
let ``ステートを読み込んで時刻が戻っても PLAY は次のコマで呼ばれる`` () =
    let emu = loadEmu (nsf 1 1 0x8000 0 noBanks program)
    let e = emu :> FsNes.Core.IEmulator

    for _ in 1..10 do
        e.RunFrame()

    let saved = emu.SaveStateDto()

    for _ in 1..600 do
        e.RunFrame()

    emu.LoadStateDto saved
    let before = (Option.get emu.Nsf).PlayCalls
    e.RunFrame()
    (Option.get emu.Nsf).PlayCalls |> should equal (before + 1)

[<Fact>]
let ``先の時刻のステートを読んでも PLAY をまとめて呼ばない`` () =
    let emu = loadEmu (nsf 1 1 0x8000 0 noBanks program)
    let e = emu :> FsNes.Core.IEmulator
    let early = emu.SaveStateDto()

    for _ in 1..600 do
        e.RunFrame()

    let late = emu.SaveStateDto()
    emu.LoadStateDto early
    e.RunFrame()
    emu.LoadStateDto late
    let before = (Option.get emu.Nsf).PlayCalls
    e.RunFrame()
    (Option.get emu.Nsf).PlayCalls - before |> should be (lessThanOrEqualTo 2)

[<Fact>]
let ``NSF のリセットはいまの曲を最初から流す`` () =
    let emu = loadEmu (nsf 3 2 0x8000 0 noBanks program)
    let e = emu :> FsNes.Core.IEmulator

    for _ in 1..10 do
        e.RunFrame()

    (emu :> FsNes.Core.ISoftReset).SoftReset()
    let p = Option.get emu.Nsf
    (p.Song, p.PlayCalls) |> should equal (1, 0)
    NesMachine.peek emu.Machine 0x0001us |> should equal 0uy
    e.RunFrame()
    p.PlayCalls |> should equal 1

[<Fact>]
let ``NSF の画面は背景の黒で埋まる`` () =
    match NesEmulator.LoadNsf(nsf 1 1 0x8000 0 noBanks program) with
    | Error e -> failwithf "%A" e
    | Ok emu ->
        for _ in 1..3 do
            (emu :> FsNes.Core.IEmulator).RunFrame()

        let fb = (emu :> FsNes.Core.IEmulator).FrameBuffer
        fb |> Array.distinct |> Array.length |> should equal 1
        let px = fb.[0]

        [ px &&& 0xFFu; (px >>> 8) &&& 0xFFu; (px >>> 16) &&& 0xFFu ]
        |> List.max
        |> should be (lessThan 0x20u)
