module FsNes.Core.Tests.Integration.Apu.ExpansionCatchUpTests

open Xunit
open FsNes.Core
open FsNes.Core.Emulator

let private spin = [| 0x4Cuy; 0x00uy; 0xE0uy |]

let private counting = [| 0xE6uy; 0x10uy; 0xEAuy; 0x4Cuy; 0x00uy; 0xE0uy |]

let private load (number: int) (program: byte[]) (deferred: bool) : NesEmulator =
    let header = Array.zeroCreate<byte> 16
    Array.blit [| 0x4Euy; 0x45uy; 0x53uy; 0x1Auy; 8uy; 8uy |] 0 header 0 6
    header.[6] <- byte ((number &&& 0x0F) <<< 4)
    header.[7] <- byte (number &&& 0xF0)
    let bank = Array.zeroCreate<byte> 0x2000
    Array.blit program 0 bank 0 program.Length
    Array.blit [| 0x00uy; 0xE0uy; 0x00uy; 0xE0uy; 0x00uy; 0xE0uy |] 0 bank 0x1FFA 6

    let rom =
        Array.concat [ header; Array.concat (Array.replicate 16 bank); Array.zeroCreate 0x10000 ]

    match NesEmulator.LoadRomBytes rom with
    | Ok emu ->
        NesMachine.setApuCatchUp deferred emu.Machine
        emu
    | Error e -> failwith $"読み込めない {e}"

let private through (select: int) (data: int) (pairs: (int * int) list) : (int * int) list =
    pairs
    |> List.collect (fun (register, value) -> [ select, register; data, value ])

let private tone (number: int) : (int * int) list =
    match number with
    | 5 ->
        [ 0x5015, 3
          0x5000, 0xBF
          0x5002, 200
          0x5003, 1
          0x5004, 0x7F
          0x5006, 80
          0x5007, 0
          0x5011, 40 ]
    | 19 ->
        List.concat
            [ [ 0xE000, 0; 0xF800, 0x80 ]
              [ for i in 0..15 -> 0x4800, (i * 0x31) &&& 0xFF ]
              [ 0xF800, 0xF8 ]
              [ for v in [ 0x00; 0x00; 0x40; 0x00; 0xE0; 0x00; 0x00; 0x0F ] -> 0x4800, v ] ]
    | 24 ->
        [ 0x9000, 0x3F
          0x9001, 0x80
          0x9002, 0x81
          0xB000, 0x10
          0xB001, 0x50
          0xB002, 0x81 ]
    | 69 -> through 0xC000 0xE000 [ 0, 0x50; 7, 0x3E; 8, 0x0F ]
    | 85 -> through 0x9010 0x9030 [ 0x30, 0x10; 0x10, 0x80; 0x20, 0x15 ]
    | n -> failwith $"音源の無いマッパー {n}"

let private write (emu: NesEmulator) (writes: (int * int) list) : unit =
    for addr, value in writes do
        NesMachine.write emu.Machine (uint16 addr) (byte value)

let private step (count: int) (emu: NesEmulator) : unit =
    for _ in 1..count do
        NesMachine.stepInPlace emu.Machine |> ignore

let private apuTone =
    [ 0x4015, 0x0F
      0x4000, 0xBF
      0x4002, 0x90
      0x4003, 0x01
      0x400C, 0x3A
      0x400E, 0x04 ]

let private play (number: int) (program: byte[]) (stems: bool) : unit =
    let mutable slow = load number program false
    let mutable fast = load number program true

    let both (f: NesEmulator -> unit) =
        f slow
        f fast

    let heard = ResizeArray<int16>()

    let drain (what: string) =
        let take (emu: NesEmulator) =
            if stems then
                let samples, parts = (emu :> IAudioStems).DrainAudioStems()
                samples, parts
            else
                (emu :> IEmulator).DrainAudio(), [||]

        let expected, expectedParts = take slow
        let actual, actualParts = take fast
        heard.AddRange expected
        Assert.True((expected = actual), $"{number} 番 {what}: 音が違う（{expected.Length} / {actual.Length} 標本）")
        Assert.True((expectedParts = actualParts), $"{number} 番 {what}: チャンネル別の音が違う")

    both (fun emu -> (emu :> IAudioStems).StemsEnabled <- stems)

    for frame in 1..24 do
        both (step (frame * 37))

        if frame = 3 then
            both (fun emu -> write emu (tone number))

        if frame = 6 then
            both (fun emu -> write emu apuTone)

        if frame % 5 = 0 then
            both (fun emu -> write emu [ List.last (tone number) ])

        both (step 211)

        if frame = 9 || frame = 17 then
            drain $"{frame} コマ目のセーブの前"
            let saved = (slow :> ISaveState).SaveState()
            Assert.Equal<byte[]>(saved, (fast :> ISaveState).SaveState())

            if frame = 9 then
                slow <- load number program false
                fast <- load number program true
                both (fun emu -> (emu :> IAudioStems).StemsEnabled <- stems)

            both (fun emu ->
                (emu :> ISaveState).LoadState saved
                (emu :> IEmulator).DrainAudio() |> ignore)

        if frame = 13 then
            NesMachine.setApuCatchUp false fast.Machine

        if frame = 14 then
            NesMachine.setApuCatchUp true fast.Machine

        both (fun emu -> (emu :> IEmulator).RunFrame())

        if frame % 3 <> 1 then
            drain $"{frame} コマ目"

    Assert.False(NesMachine.apuDeferred slow.Machine)
    Assert.True(NesMachine.apuDeferred fast.Machine)
    Assert.True(Seq.length (Seq.distinct heard) > 3, $"{number} 番: 音が鳴っていない")

[<Theory>]
[<InlineData(5)>]
[<InlineData(19)>]
[<InlineData(24)>]
[<InlineData(69)>]
[<InlineData(85)>]
let ``拡張音源が鳴っていても、まとめて進めた音は 1 サイクルずつ進めた音と同じ`` (number: int) =
    for program in [ spin; counting ] do
        for stems in [ false; true ] do
            play number program stems

[<Fact>]
let ``音を取り出さずに進めても、控えは溜まり続けない`` () =
    let emu = load 24 spin true
    write emu (tone 24 @ [ 0x4017, 0x40 ])
    let kept = (NesMachine.apu emu.Machine).ExpansionLevels

    for _ in 1..120 do
        (emu :> IEmulator).RunFrame()

    Assert.Same(kept, (NesMachine.apu emu.Machine).ExpansionLevels)
