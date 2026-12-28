module FsNes.Core.Tests.Unit.Ppu.SpriteLineTests

open Xunit
open FsNes.Core.Ppu

let private palette = Array.init 64 (fun i -> 0xFF000000u ||| uint32 i)

let private busOf (chr: byte[]) =
    let bus = PpuBus(chr, Horizontal)
    bus.Palette <- palette

    for i in 0..31 do
        bus.Write(0x3F00us + uint16 i, byte (i * 7 + 3) &&& 0x3Fuy)

    bus

let private untouched = 0x12345678u

let private expected (mask: byte) (bg: byte[]) (bus: PpuBus) (slots: PpuSprites.SpriteSlot[]) =
    let has bits = mask &&& bits <> 0uy
    let frame = Array.create 256 untouched
    let mutable hit = false

    for px in 0..255 do
        let dots =
            slots
            |> Array.choose (fun s ->
                let bit = 7 - (px - s.X)

                if bit < 0 || bit > 7 then
                    None
                else
                    let color = ((int s.Lo >>> bit) &&& 1) ||| (((int s.Hi >>> bit) &&& 1) <<< 1)
                    if color = 0 then None else Some(s, color))

        let clipped bits = px < 8 && not (has bits)

        if
            has PpuState.MaskBgEnable
            && bg.[px] <> 0uy
            && px <> 255
            && not (clipped PpuState.MaskBgLeftClip)
            && not (clipped PpuState.MaskSprLeftClip)
            && dots |> Array.exists (fun (s, _) -> s.OamIdx = 0)
        then
            hit <- true

        match Array.tryHead dots with
        | Some(s, color) when not (s.BehindBg && bg.[px] <> 0uy) && not (clipped PpuState.MaskSprLeftClip) ->
            frame.[px] <- palette.[int (bus.Read(uint16 (0x3F10 + int s.Palette * 4 + color)) &&& 0x3Fuy)]
        | _ -> ()

    frame, hit

[<Fact>]
let ``スプライトを重ねた行は、1 ドットずつ前から選んだのと同じ画と当たりになる`` () =
    let random = System.Random 20261226
    let bus = busOf (Array.zeroCreate 0x2000)
    let line = 17
    let mutable hits = 0

    for round in 1..20000 do
        let near = random.Next 256

        let slots: PpuSprites.SpriteSlot[] =
            Array.init (random.Next(1, 9)) (fun i ->
                { X =
                    match random.Next 6 with
                    | 0 -> random.Next 10
                    | 1 -> random.Next(244, 256)
                    | _ -> min 255 (near + random.Next 12)
                  Lo = byte (random.Next 256 &&& random.Next 256)
                  Hi = byte (random.Next 256 &&& random.Next 256)
                  Palette = byte (random.Next 4)
                  BehindBg = random.Next 2 = 0
                  OamIdx = i + (if round % 3 = 0 then 1 else 0) })

        let state = PpuState.create ()
        state.Mask <- PpuState.MaskSprEnable ||| byte (random.Next 256 &&& 0x0E)

        for px in 0..255 do
            state.BgLine.[px] <- [| 0uy; 0uy; 0uy; 0uy; 1uy; 2uy; 3uy; 0x80uy |].[random.Next 8]

        System.Array.Fill(state.FrameBuffer, untouched)
        let frame, hit = expected state.Mask state.BgLine bus slots
        PpuSprites.renderSprites state bus line slots |> ignore

        let name = $"round={round} mask=%02X{state.Mask} %A{slots}"
        Assert.True((state.FrameBuffer.[line * 256 .. line * 256 + 255] = frame), name)
        Assert.True((state.Status &&& PpuState.SpriteZeroHit <> 0uy) = hit, name)
        Assert.All(state.FrameBuffer.[.. line * 256 - 1], fun c -> Assert.Equal(untouched, c))
        Assert.All(state.FrameBuffer.[line * 256 + 256 .. line * 256 + 511], fun c -> Assert.Equal(untouched, c))

        if hit then
            hits <- hits + 1

    Assert.InRange(hits, 2000, 18000)

[<Fact>]
let ``画素を書かないときも、スプライト 0 の当たりは立つ`` () =
    let bus = busOf (Array.zeroCreate 0x2000)
    bus.SkipPixels <- true
    let state = PpuState.create ()
    state.Mask <- PpuState.MaskSprEnable ||| PpuState.MaskBgEnable
    System.Array.Fill(state.BgLine, 1uy)
    System.Array.Fill(state.FrameBuffer, untouched)

    let slot: PpuSprites.SpriteSlot =
        { X = 100
          Lo = 0xFFuy
          Hi = 0uy
          Palette = 0uy
          BehindBg = false
          OamIdx = 0 }

    PpuSprites.renderSprites state bus 0 [| slot |] |> ignore
    Assert.NotEqual(0uy, state.Status &&& PpuState.SpriteZeroHit)
    Assert.All(state.FrameBuffer, fun c -> Assert.Equal(untouched, c))

[<Fact>]
let ``索引が古くても新しくても、行を描いた結果は同じになる`` () =
    let random = System.Random 7
    let chr = Array.init 0x2000 (fun _ -> byte (random.Next 256))

    for round in 1..300 do
        let oam = Array.init 256 (fun _ -> byte (random.Next 256))

        let make () =
            let state = PpuState.create ()
            Array.blit oam 0 state.Oam 0 256
            state.Mask <- 0x1Euy
            state.Ctrl <- if round % 2 = 0 then PpuState.CtrlSpriteSize else 0uy
            System.Array.Fill(state.FrameBuffer, untouched)
            state

        let fresh, stale = make (), make ()
        let busA, busB = busOf chr, busOf chr
        System.Array.Fill(stale.Oam, 0xFFuy)
        PpuSprites.drawLine stale busB 0
        Array.blit oam 0 stale.Oam 0 256

        for line in 0..238 do
            stale.OamIndexFor <- Unchecked.defaultof<byte[]>
            PpuSprites.drawLine fresh busA line
            PpuSprites.drawLine stale busB line

        Assert.Contains(fresh.FrameBuffer, fun c -> c <> untouched)
        Assert.True((fresh.FrameBuffer = stale.FrameBuffer), $"round={round}")
        Assert.Equal(stale.Status, fresh.Status)
        Assert.True((fresh.SprHeld = stale.SprHeld), $"round={round}")
