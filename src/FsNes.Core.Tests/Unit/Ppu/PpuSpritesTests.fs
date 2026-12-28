module FsNes.Core.Tests.Unit.Ppu.PpuSpritesTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

let private mkBus () = PpuBus([||], Horizontal)

let private mkBusWith (chrRom: byte[]) = PpuBus(chrRom, Horizontal)

// どの体も画面の外（Y=0xFF）にした状態
let private mkStateCleanOam () =
    let state = PpuState.create ()

    for i in 0..63 do
        state.Oam.[i * 4] <- 0xFFuy

    state

let private mkSlot x lo hi pal behindBg oamIdx : PpuSprites.SpriteSlot =
    { X = x
      Lo = lo
      Hi = hi
      Palette = pal
      BehindBg = behindBg
      OamIdx = oamIdx }

[<Fact>]
let ``spriteHeight は 8x8 モードで 8 を返す`` () =
    PpuSprites.spriteHeight 0x00uy |> should equal 8

[<Fact>]
let ``spriteHeight は 8x16 モードで 16 を返す`` () =
    // PPUCTRL bit5
    PpuSprites.spriteHeight 0x20uy |> should equal 16

[<Fact>]
let ``spritePatternAddr 8x8 ctrl=$00 tile=0 row=0 plane=0 は $0000`` () =
    PpuSprites.spritePatternAddr 0x00uy 0x00uy 0 0 |> should equal 0x0000us

[<Fact>]
let ``spritePatternAddr 8x8 ctrl=$08 は pattern table $1000 を選択する`` () =
    // PPUCTRL bit3
    PpuSprites.spritePatternAddr 0x08uy 0x00uy 0 0 |> should equal 0x1000us

[<Fact>]
let ``spritePatternAddr 8x8 tile=2 row=3 plane=1 は $002B`` () =
    // tile<<4 = $20、row + plane*8 = $0B
    PpuSprites.spritePatternAddr 0x00uy 0x02uy 3 1 |> should equal 0x002Bus

[<Fact>]
let ``spritePatternAddr 8x16 tile=$00 row=0 は $0000 の top tile を選択する`` () =
    // 番号の bit0 が 0 なら $0000 の表
    PpuSprites.spritePatternAddr 0x20uy 0x00uy 0 0 |> should equal 0x0000us

[<Fact>]
let ``spritePatternAddr 8x16 tile=$00 row=8 は bottom tile を選択する`` () =
    // 9 行目からは次のタイル
    PpuSprites.spritePatternAddr 0x20uy 0x00uy 8 0 |> should equal 0x0010us

[<Fact>]
let ``spritePatternAddr 8x16 tile=$01 row=0 は pattern table $1000 を選択する`` () =
    // 番号の bit0 が 1 なら $1000 の表
    PpuSprites.spritePatternAddr 0x20uy 0x01uy 0 0 |> should equal 0x1000us

[<Fact>]
let ``spritePatternAddr 8x16 tile=$01 row=9 plane=0 は $1011`` () =
    // 下のタイルの 2 行目
    PpuSprites.spritePatternAddr 0x20uy 0x01uy 9 0 |> should equal 0x1011us

[<Fact>]
let ``evaluateSprites は scanline に sprite が無いとき空を返す`` () =
    let state = mkStateCleanOam ()
    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 50
    slots.Length |> should equal 0

[<Fact>]
let ``evaluateSprites は scanline 上の 1 つの sprite を見つける`` () =
    let state = mkStateCleanOam ()
    // Y=20 → sprY=21
    state.Oam.[0] <- 20uy // Y
    state.Oam.[1] <- 5uy // tile
    state.Oam.[2] <- 0uy // attrs
    state.Oam.[3] <- 10uy // X
    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21
    slots.Length |> should equal 1
    slots.[0].X |> should equal 10
    slots.[0].OamIdx |> should equal 0

[<Fact>]
let ``evaluateSprites は選択を 8 sprite に制限する`` () =
    let state = mkStateCleanOam ()
    // 9 体を同じ行（21）に置く
    for i in 0..8 do
        state.Oam.[i * 4 + 0] <- 20uy
        state.Oam.[i * 4 + 1] <- byte i
        state.Oam.[i * 4 + 2] <- 0uy
        state.Oam.[i * 4 + 3] <- byte (i * 8)

    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21
    slots.Length |> should equal 8

[<Fact>]
let ``evaluateSprites は OAM の 32 番以降だけが乗っている行でも sprite を見つける`` () =
    let state = mkStateCleanOam ()

    for i in [ 40; 63 ] do
        state.Oam.[i * 4] <- 20uy

    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21
    slots |> Array.map (fun s -> s.OamIdx) |> should equal [| 40; 63 |]

[<Fact>]
let ``evaluateSprites は OAM の前半と後半をまたいで 8 sprite を選ぶ`` () =
    let state = mkStateCleanOam ()

    for i in [ 0; 1; 2; 3; 4; 5; 6; 32; 33 ] do
        state.Oam.[i * 4] <- 20uy

    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21

    slots
    |> Array.map (fun s -> s.OamIdx)
    |> should equal [| 0; 1; 2; 3; 4; 5; 6; 32 |]

[<Fact>]
let ``evaluateSprites は AttrFlipV がセットされているとき vertical flip を適用する`` () =
    let state = mkStateCleanOam ()
    // Y=0 は行 1 が 1 行目。上下反転なので、絵は 8 行目（$0007）を読む
    state.Oam.[0] <- 0uy
    state.Oam.[1] <- 0uy
    state.Oam.[2] <- PpuSprites.AttrFlipV
    state.Oam.[3] <- 0uy
    let chrRom = Array.zeroCreate 0x2000
    chrRom.[0x0007] <- 0xFFuy
    let _, slots = PpuSprites.evaluateSprites state (mkBusWith chrRom) 1
    slots.Length |> should equal 1
    slots.[0].Lo |> should equal 0xFFuy

[<Fact>]
let ``evaluateSprites は AttrFlipH がセットされているとき horizontal flip を適用する`` () =
    let state = mkStateCleanOam ()
    // 1 行目の絵は bit0 だけ。左右反転で bit7 に移る
    state.Oam.[0] <- 0uy
    state.Oam.[1] <- 0uy
    state.Oam.[2] <- PpuSprites.AttrFlipH
    state.Oam.[3] <- 0uy
    let chrRom = Array.zeroCreate 0x2000
    chrRom.[0x0000] <- 0x01uy // bit0
    let _, slots = PpuSprites.evaluateSprites state (mkBusWith chrRom) 1
    slots.Length |> should equal 1
    slots.[0].Lo |> should equal 0x80uy

// 体の数だけでなく、どの体をどの順で選ぶかも見る。引き方を変えると、数は同じまま順だけ壊れることがある

[<Fact>]
let ``evaluateSprites は 9 体が重なったとき OAM index の小さい 8 体を index 順に選ぶ`` () =
    let state = mkStateCleanOam ()

    for i in 0..8 do
        state.Oam.[i * 4 + 0] <- 20uy
        state.Oam.[i * 4 + 1] <- byte i
        state.Oam.[i * 4 + 2] <- 0uy
        state.Oam.[i * 4 + 3] <- byte (i * 8)

    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21

    slots |> Array.map (fun s -> s.OamIdx) |> should equal [| 0..7 |]

[<Fact>]
let ``evaluateSprites は飛び飛びの OAM index でも index 順に詰める`` () =
    let state = mkStateCleanOam ()

    for i in [ 3; 10; 40 ] do
        state.Oam.[i * 4 + 0] <- 20uy
        state.Oam.[i * 4 + 3] <- byte i

    let _, slots = PpuSprites.evaluateSprites state (mkBus ()) 21

    slots |> Array.map (fun s -> s.OamIdx) |> should equal [| 3; 10; 40 |]

[<Fact>]
let ``evaluateSprites は 8x8 で row=7 を含み row=8 を含まない`` () =
    // Y=20 → sprY=21。28 行目が 8 行目の絵、29 行目は外
    let mk () =
        let s = mkStateCleanOam ()
        s.Oam.[0] <- 20uy
        s

    let _, inLast = PpuSprites.evaluateSprites (mk ()) (mkBus ()) 28
    let _, outFirst = PpuSprites.evaluateSprites (mk ()) (mkBus ()) 29

    inLast.Length |> should equal 1
    outFirst.Length |> should equal 0

[<Fact>]
let ``evaluateSprites は 8x16 で row=15 まで含む`` () =
    // Y=20 → sprY=21。36 行目が 16 行目の絵、37 行目は外
    let mk () =
        let s = mkStateCleanOam ()
        s.Ctrl <- 0x20uy
        s.Oam.[0] <- 20uy
        s

    let _, inLast = PpuSprites.evaluateSprites (mk ()) (mkBus ()) 36
    let _, outFirst = PpuSprites.evaluateSprites (mk ()) (mkBus ()) 37

    inLast.Length |> should equal 1
    outFirst.Length |> should equal 0

[<Fact>]
let ``renderSprites は透明な BG 上に sprite pixel を描画する`` () =
    let state =
        { PpuState.create () with
            Mask = 0x10uy } // スプライト有効
    // X=10 の左端の 1 画素だけ色 1
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 1 |]
    let bus = mkBus ()
    // $3F11 はスプライトのパレット 0 の色 1
    bus.Write(0x3F11us, 0x10uy)
    let state' = PpuSprites.renderSprites state bus 0 slots
    let expectedColor = Palette.nesColors.[0x10]
    state'.FrameBuffer.[10] |> should equal expectedColor

[<Fact>]
let ``renderSprites は priority がセットされているとき不透明な BG の背後に描画しない`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy } // 両方出す
    // 背景は不透明
    state.BgLine.[10] <- 1uy
    let bgColor = 0xFF112233u
    state.FrameBuffer.[10] <- bgColor
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy true 1 |] // BehindBg = true
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.FrameBuffer.[10] |> should equal bgColor

[<Fact>]
let ``renderSprites は sprite0 が不透明な BG と重なるとき SpriteZeroHit を設定する`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[10] <- 1uy // BG 不透明
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 0 |] // OamIdx=0 = スプライト 0
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal PpuState.SpriteZeroHit

[<Fact>]
let ``renderSprites は X=255 で SpriteZeroHit を設定しない`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[255] <- 1uy
    // px=255 は当たりの対象から外れる
    let slots = [| mkSlot 255 0x80uy 0x00uy 0uy false 0 |]
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites は sprite が disabled のとき state を変更せず返す`` () =
    let state =
        { PpuState.create () with
            Mask = 0x00uy }

    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 0 |]
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy
    state'.FrameBuffer.[10] |> should equal 0u

// 当たるのは、スプライト 0 と背景の不透明な画素が重なったとき。両方が表示中で、px が 255 でないことも要る

[<Fact>]
let ``renderSprites は BG が透明ならヒットしない（重なりが成立しない）`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy }
    // BgLine[10] は 0（透明）のまま
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 0 |] // OamIdx=0・不透明
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites は スプライト 0 以外では重なってもヒットしない`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[10] <- 1uy // BG 不透明
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 1 |] // OamIdx=1
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites は スプライト 0 の透明ピクセルではヒットしない`` () =
    // Lo=Hi=0 は全部透明
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[10] <- 1uy // BG 不透明
    let slots = [| mkSlot 10 0x00uy 0x00uy 0uy false 0 |] // OamIdx=0 だが全ピクセル透明
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites は BG 表示無効ならヒットしない（スプライトのみ有効）`` () =
    let state =
        { PpuState.create () with
            Mask = 0x10uy }

    state.BgLine.[10] <- 1uy // 背景の画素はあるが、表示は切ってある
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy false 0 |]
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites はヒット判定が BehindBg 優先度と独立（隠れても立つ）`` () =
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[10] <- 1uy // BG 不透明
    let bgColor = 0xFF112233u
    state.FrameBuffer.[10] <- bgColor
    let slots = [| mkSlot 10 0x80uy 0x00uy 0uy true 0 |] // OamIdx=0・BehindBg=true
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.FrameBuffer.[10] |> should equal bgColor
    state'.Status &&& PpuState.SpriteZeroHit |> should equal PpuState.SpriteZeroHit

// 左端 8 画素では、背景（$2001 bit1）かスプライト（bit2）のどちらかを隠していれば当たらない。出典: NESdev

[<Fact>]
let ``renderSprites は背景の左端を隠している（bit1=0）と px0-7 では sprite0 hit しない`` () =
    // 0x1C = 両方表示、左端はスプライトだけ出す
    let state =
        { PpuState.create () with
            Mask = 0x1Cuy }

    state.BgLine.[0] <- 1uy // BG 不透明（px=0）
    let slots = [| mkSlot 0 0x80uy 0x00uy 0uy false 0 |] // X=0・OamIdx=0・bit7=1（px=0 で不透明）
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites はスプライトの左端を隠している（bit2=0）と px0-7 では sprite0 hit しない`` () =
    // 0x1A = 両方表示、左端は背景だけ出す
    let state =
        { PpuState.create () with
            Mask = 0x1Auy }

    state.BgLine.[0] <- 1uy
    let slots = [| mkSlot 0 0x80uy 0x00uy 0uy false 0 |]
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal 0uy

[<Fact>]
let ``renderSprites は両方の左端を出していれば（bit1=bit2=1）px0-7 でも sprite0 hit する`` () =
    let state =
        { PpuState.create () with
            Mask = 0x1Euy }

    state.BgLine.[0] <- 1uy
    let slots = [| mkSlot 0 0x80uy 0x00uy 0uy false 0 |]
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal PpuState.SpriteZeroHit

[<Fact>]
let ``renderSprites は左端を隠していても px>=8 なら sprite0 hit する`` () =
    // 0x18 = 両方表示、左端はどちらも隠す
    let state =
        { PpuState.create () with
            Mask = 0x18uy }

    state.BgLine.[8] <- 1uy // BG 不透明（px=8）
    let slots = [| mkSlot 8 0x80uy 0x00uy 0uy false 0 |] // 隠す範囲の外
    let bus = mkBus ()
    let state' = PpuSprites.renderSprites state bus 0 slots
    state'.Status &&& PpuState.SpriteZeroHit |> should equal PpuState.SpriteZeroHit

// evaluateSprites は、行ごとのスプライトの索引を作って使い回す。OAM の中身が変わったときと、配列ごと替わったときに作り直す
// 作り直さないと、1 回目は正しく、2 回目から古い絵になる

[<Fact>]
let ``evaluateSprites は $2004 で OAM が変わったら索引を作り直す`` () =
    let state = mkStateCleanOam ()
    let bus = mkBus ()

    // 1 回目: どの体も画面の外
    let _, before = PpuSprites.evaluateSprites state bus 0
    before.Length |> should equal 0

    // $2004 から 3 番の体の Y を 0 にする。出るのは行 1 から
    state.OamAddr <- 3uy * 4uy
    PpuRegisters.writeOamData state 0x00uy |> ignore

    // 索引が古いままなら 0 体になる
    let _, after = PpuSprites.evaluateSprites state bus 1
    after.Length |> should equal 1
    after.[0].OamIdx |> should equal 3

[<Fact>]
let ``evaluateSprites は OAM が参照ごと差し替わったら索引を作り直す`` () =
    let state = mkStateCleanOam ()
    let bus = mkBus ()

    // 1 回目で索引を作らせる
    let _, before = PpuSprites.evaluateSprites state bus 1
    before.Length |> should equal 0

    // セーブの復元と同じく、配列ごと差し替える。5 番の体が行 1 にいる
    let restored = Array.create 256 0xFFuy
    restored.[5 * 4] <- 0x00uy
    let state2 = { state with Oam = restored }

    let _, after = PpuSprites.evaluateSprites state2 bus 1
    after.Length |> should equal 1
    after.[0].OamIdx |> should equal 5

[<Fact>]
let ``evaluateSprites は OAM DMA のあとも索引を作り直す`` () =
    // OAM DMA も writeOamData を 256 回呼ぶので、同じ道を直に通す
    let state = mkStateCleanOam ()
    let bus = mkBus ()

    let _, before = PpuSprites.evaluateSprites state bus 1
    before.Length |> should equal 0

    state.OamAddr <- 0uy

    for i in 0..255 do
        // 7 番の体だけ行 1 に置く
        let v = if i = 7 * 4 then 0x00uy else 0xFFuy
        PpuRegisters.writeOamData state v |> ignore

    let _, after = PpuSprites.evaluateSprites state bus 1
    after.Length |> should equal 1
    after.[0].OamIdx |> should equal 7

let private frameWith (placeSprites: byte[] -> unit) : uint32[] =
    let chr = Array.zeroCreate 8192

    for r in 0..7 do
        chr.[16 + r] <- 0xFFuy

    let bus = mkBusWith chr
    bus.PaletteRam.[0x11] <- 0x16uy
    let state = mkStateCleanOam ()
    state.Mask <- PpuState.MaskSprEnable ||| PpuState.MaskSprLeftClip
    placeSprites state.Oam
    Ppu.tick state bus (341 * 262) |> ignore
    state.FrameBuffer

let private place (oam: byte[]) (i: int) (y: byte) (x: byte) =
    oam.[i * 4] <- y
    oam.[i * 4 + 1] <- 1uy
    oam.[i * 4 + 2] <- 0uy
    oam.[i * 4 + 3] <- x

[<Fact>]
let ``8 体の行のあとに 1 体の行を描いても、前の行の残りは描かない`` () =
    let busy =
        frameWith (fun oam ->
            for i in 0..7 do
                place oam i 9uy (byte (32 + i * 16))

            place oam 8 39uy 0uy)

    let alone = frameWith (fun oam -> place oam 8 39uy 0uy)

    busy.[10 * 256 + 32] |> should not' (equal busy.[10 * 256 + 200])
    busy.[40 * 256] |> should not' (equal busy.[40 * 256 + 200])
    busy.[40 * 256 .. 48 * 256 - 1] |> should equal alone.[40 * 256 .. 48 * 256 - 1]

[<Fact>]
let ``別のスレッドで何台描いても、1 台で描いた画面と同じになる`` () =
    let draw () =
        frameWith (fun oam ->
            for i in 0..63 do
                place oam i (byte (9 + i / 8 * 20)) (byte (i % 8 * 30)))

    let alone = draw ()
    let wrong = ref 0

    System.Threading.Tasks.Parallel.For(
        0,
        400,
        fun _ ->
            if draw () <> alone then
                System.Threading.Interlocked.Increment wrong |> ignore
    )
    |> ignore

    wrong.Value |> should equal 0

// 行 20 で、OAM の Y が 20 の体が範囲に入る。選び出しはドット 65 から、範囲の中は 8 ドット、外は 2 ドットで進む
let private mkCrowd (indices: int list) (cycle: int) =
    let state = mkStateCleanOam ()
    state.Mask <- 0x1Euy
    state.Scanline <- 20
    state.Cycle <- cycle

    for i in indices do
        state.Oam.[i * 4] <- 20uy

    state

let private overflowed (state: PpuState) =
    PpuSprites.settleOverflow state
    state.Status &&& PpuState.SpriteOverflow <> 0uy

[<Theory>]
[<InlineData(8, 129, false)>]
[<InlineData(8, 130, true)>]
let ``settleOverflow は 9 体目を見つけたドットの次から立てる`` (ninth: int, cycle: int, expected: bool) =
    mkCrowd ([ 0..7 ] @ [ ninth ]) cycle |> overflowed |> should equal expected

[<Theory>]
[<InlineData(149, false)>]
[<InlineData(150, true)>]
let ``settleOverflow は範囲外の体を飛ばすのにかかるドットを数える`` (cycle: int, expected: bool) =
    mkCrowd [ 10..18 ] cycle |> overflowed |> should equal expected

[<Fact>]
let ``settleOverflow は 8 体ちょうどでは立てない`` () =
    mkCrowd [ 0..7 ] 256 |> overflowed |> should equal false

[<Fact>]
let ``settleOverflow は 8 体のあと範囲外を 1 体はさむと、次の体の Y でなくタイル番号を Y として読む`` () =
    mkCrowd ([ 0..7 ] @ [ 9 ]) 256 |> overflowed |> should equal false

    let wrong = mkCrowd [ 0..7 ] 256
    wrong.Oam.[9 * 4 + 1] <- 20uy
    overflowed wrong |> should equal true

[<Fact>]
let ``settleOverflow のずれた読みは 4 体で Y に戻る`` () =
    mkCrowd ([ 0..7 ] @ [ 12 ]) 256 |> overflowed |> should equal true
    mkCrowd ([ 0..7 ] @ [ 11 ]) 256 |> overflowed |> should equal false

[<Theory>]
[<InlineData(0uy, 28, false)>]
[<InlineData(0uy, 27, true)>]
[<InlineData(0x20uy, 35, true)>]
[<InlineData(0x20uy, 36, false)>]
let ``settleOverflow はスプライトの高さで範囲を決める`` (ctrl: byte, line: int, expected: bool) =
    let state = mkCrowd [ 0..8 ] 256
    state.Ctrl <- ctrl
    state.Scanline <- line
    overflowed state |> should equal expected

[<Fact>]
let ``settleOverflow は Y が前後にばらけた 9 体でも立てる`` () =
    let state = mkCrowd [] 256
    state.Ctrl <- 0x20uy
    state.Scanline <- 35

    for i in 0..8 do
        state.Oam.[i * 4] <- byte (if i % 2 = 0 then 20 else 35)

    overflowed state |> should equal true

// 64 体を頭から 1 体ずつ数える。9 体目を探すあいだは、範囲外のたびに読む列もずれる
let private overflowsFromStart (oam: byte[]) (line: int) (height: int) =
    let inRange at =
        let row = line - int oam.[at]
        row >= 0 && row < height

    let rec first n found =
        if n = 64 then
            false
        elif found = 8 then
            ninth n 0
        else
            first (n + 1) (if inRange (n * 4) then found + 1 else found)

    and ninth n m =
        n < 64 && (inRange (n * 4 + m) || ninth (n + 1) ((m + 1) % 4))

    first 0 0

[<Theory>]
[<InlineData(0uy, 8)>]
[<InlineData(0x20uy, 16)>]
let ``settleOverflow は、混んだ行と空いた行が混ざっても全部の行で頭から数えた答えと同じ`` (ctrl: byte, height: int) =
    let random = System.Random 1
    let mutable set = 0
    let mutable clear = 0

    for _ in 1..300 do
        let state = mkStateCleanOam ()
        random.NextBytes state.Oam
        let top = [| 0; 224; random.Next 240 |].[random.Next 3]
        let spread = 1 + random.Next 24

        for i in 0..63 do
            if random.Next 4 = 0 then
                state.Oam.[i * 4] <- byte (min 255 (top + random.Next spread))

        state.Mask <- 0x1Euy
        state.Ctrl <- ctrl
        state.Cycle <- 256

        for line in 0..239 do
            let expected = overflowsFromStart state.Oam line height
            state.Scanline <- line
            state.Status <- 0uy

            if overflowed state <> expected then
                failwithf "行 %d: 期待 %b" line expected

            if expected then set <- set + 1 else clear <- clear + 1

    set |> should be (greaterThan 1000)
    clear |> should be (greaterThan 1000)

[<Theory>]
[<InlineData(0, 0uy, 0)>]
[<InlineData(0, 0uy, 7)>]
[<InlineData(0, 0x20uy, 15)>]
[<InlineData(239, 0uy, 239)>]
[<InlineData(232, 0uy, 239)>]
[<InlineData(224, 0x20uy, 239)>]
let ``settleOverflow は画面の上と下の端の行でも立てる`` (y: int, ctrl: byte, line: int) =
    let state = mkCrowd [] 256

    for i in 0..8 do
        state.Oam.[i * 4] <- byte y

    state.Ctrl <- ctrl
    state.Scanline <- line
    overflowed state |> should equal true

[<Fact>]
let ``settleOverflow は OAM を書き換えたあと数え直す`` () =
    let state = mkCrowd [ 0..7 ] 256
    overflowed state |> should equal false
    state.OamAddr <- 8uy * 4uy
    state.Scanline <- 245
    PpuRegisters.writeOamData state 20uy |> ignore
    state.Scanline <- 20
    state.OamAddr <- 0uy
    state.Oam.[8 * 4] |> should equal 20uy
    overflowed state |> should equal true

[<Theory>]
[<InlineData(0x00uy, false)>]
[<InlineData(0x08uy, true)>]
[<InlineData(0x10uy, true)>]
let ``settleOverflow は背景かスプライトの片方でも出ていれば立てる`` (mask: byte, expected: bool) =
    let state = mkCrowd [ 0..8 ] 256
    state.Mask <- mask
    overflowed state |> should equal expected

[<Fact>]
let ``settleOverflow は見えない走査線では立てない`` () =
    let at (line: int) =
        let state = mkCrowd [] 256
        state.Scanline <- line

        for i in 0..8 do
            state.Oam.[i * 4] <- 238uy

        overflowed state

    at 239 |> should equal true
    at 240 |> should equal false
    at 241 |> should equal false

// スプライト 0 は走査線 10〜17 にかかり、タイル 1 の左上の 1 画素だけが不透明。背景は $1000 側のタイル 0 で全面が不透明
let private mkHitScene (x: int) (cycle: int) =
    let chr = Array.zeroCreate<byte> 8192
    chr.[0x10] <- 0x80uy

    for row in 0..7 do
        chr.[0x1000 + row] <- 0xFFuy

    let state = mkStateCleanOam ()
    state.Ctrl <- PpuState.CtrlBgPattern
    state.Mask <- 0x1Euy
    state.Scanline <- 10
    state.Cycle <- cycle
    state.Oam.[0] <- 9uy
    state.Oam.[1] <- 1uy
    state.Oam.[2] <- 0uy
    state.Oam.[3] <- byte x
    state, mkBusWith chr

let private settled (state: PpuState, bus: PpuBus) =
    PpuSprites.settleZeroHit state bus
    state.Status &&& PpuState.SpriteZeroHit <> 0uy

[<Theory>]
[<InlineData(0, 1, false)>]
[<InlineData(0, 2, true)>]
[<InlineData(100, 101, false)>]
[<InlineData(100, 102, true)>]
[<InlineData(253, 254, false)>]
[<InlineData(253, 255, true)>]
let ``settleZeroHit は重なる画素の 2 ドットあとから当たりを立てる`` (x: int, cycle: int, expected: bool) =
    settled (mkHitScene x cycle) |> should equal expected

[<Theory>]
[<InlineData(108, false)>]
[<InlineData(109, true)>]
let ``settleZeroHit は左右反転した画素の位置で数える`` (cycle: int, expected: bool) =
    let state, bus = mkHitScene 100 cycle
    state.Oam.[2] <- PpuSprites.AttrFlipH
    settled (state, bus) |> should equal expected

[<Fact>]
let ``settleZeroHit は上下反転したスプライトの行を引く`` () =
    let state, bus = mkHitScene 100 200
    state.Oam.[2] <- PpuSprites.AttrFlipV
    settled (state, bus) |> should equal false
    state.Scanline <- 17
    settled (state, bus) |> should equal true

[<Theory>]
[<InlineData(0, 0x00uy, 10)>]
[<InlineData(10, 0x00uy, 10)>]
[<InlineData(11, 0x00uy, System.Int32.MaxValue)>]
[<InlineData(0, 0x80uy, 17)>]
[<InlineData(17, 0x80uy, 17)>]
[<InlineData(18, 0x80uy, System.Int32.MaxValue)>]
let ``zeroHitLine は、今の行から後ろで最初に絵のある行を返す`` (line: int, attr: byte, expected: int) =
    let state, bus = mkHitScene 100 200
    state.Scanline <- line
    state.Oam.[2] <- attr
    PpuSprites.zeroHitLine state bus |> should equal expected

// MMC2・MMC4 は描画の読みで絵のバンクが替わるので、今のバンクで先の行の絵を見ても当てにならない
[<Theory>]
[<InlineData(0, 10)>]
[<InlineData(12, 12)>]
[<InlineData(18, System.Int32.MaxValue)>]
let ``zeroHitLine は、描画の読みでバンクが替わるマッパーでは絵を見ずに重なり始める行を返す`` (line: int, expected: int) =
    let state, bus = mkHitScene 100 200
    bus.SuppressDuringRender <- false
    state.Scanline <- line
    state.Oam.[2] <- PpuSprites.AttrFlipV
    PpuSprites.zeroHitLine state bus |> should equal expected

// 途中で止めて残したスプライトは、OAM の Y と関係なく今の行で当たりうる
[<Fact>]
let ``zeroHitLine は、残したスプライトを出しているあいだは先の行を返さない`` () =
    let state, bus = mkHitScene 100 200
    state.Scanline <- 5
    state.SprHeld.[32] <- 1uy
    PpuSprites.zeroHitLine state bus |> should be (lessThan 5)

[<Theory>]
[<InlineData(9)>]
[<InlineData(18)>]
[<InlineData(240)>]
let ``settleZeroHit はスプライト 0 のかからない走査線では立てない`` (line: int) =
    let state, bus = mkHitScene 100 200
    state.Scanline <- line
    settled (state, bus) |> should equal false

[<Fact>]
let ``settleZeroHit は背景が透明なら立てない`` () =
    let state, bus = mkHitScene 100 200
    state.Ctrl <- 0uy
    settled (state, bus) |> should equal false

[<Theory>]
[<InlineData(0x16uy)>]
[<InlineData(0x0Euy)>]
let ``settleZeroHit は背景かスプライトが切れていれば立てない`` (mask: byte) =
    let state, bus = mkHitScene 100 200
    state.Mask <- mask
    settled (state, bus) |> should equal false

[<Theory>]
[<InlineData(0x1Cuy)>]
[<InlineData(0x1Auy)>]
let ``settleZeroHit は左端 8 ドットを隠しているときそこでは立てない`` (mask: byte) =
    let hidden, hiddenBus = mkHitScene 7 200
    hidden.Mask <- mask
    settled (hidden, hiddenBus) |> should equal false

    let shown, shownBus = mkHitScene 8 200
    shown.Mask <- mask
    settled (shown, shownBus) |> should equal true

// 背景の 1 タイルだけを不透明にし、その右隣と左隣では立たないことまで見る。行の頭から読んだ数が違っても答えは同じ
[<Theory>]
[<InlineData(0uy)>]
[<InlineData(5uy)>]
let ``settleZeroHit は読み込み済みのタイルでもまだのタイルでも同じ画素を見る`` (fineX: byte) =
    let hitAt (x: int) (tiles: int) =
        let state, bus = mkHitScene x 255
        state.X <- fineX

        for i in 0..31 do
            bus.Write(0x2000us + uint16 i, (if i = 12 then 0uy else 2uy))

        PpuBackground.catchUpFetch state bus tiles |> ignore
        settled (state, bus)

    let left = 12 * 8 - int fineX

    for tiles in [ 0; 3; 12; 13; 33 ] do
        hitAt (left - 1) tiles |> should equal false
        hitAt left tiles |> should equal true
        hitAt (left + 7) tiles |> should equal true
        hitAt (left + 8) tiles |> should equal false

[<Fact>]
let ``settleZeroHit はマッパーへアドレスを知らせない`` () =
    let state, bus = mkHitScene 100 200
    let mutable seen = 0
    bus.OnAddress <- fun _ -> seen <- seen + 1
    settled (state, bus) |> should equal true
    seen |> should equal 0
    bus.SuppressA12 |> should equal false
