module FsNes.Core.Tests.Unit.Ppu.PpuBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

[<Fact>]
let ``PpuBus CHR-RAM（CHR サイズ 0）は書き込み可能で読み戻せる`` () =
    // CHR バンク数 0 は CHR-RAM
    let bus = PpuBus([||], Horizontal)
    bus.Write(0x0000us, 0x12uy)
    bus.Write(0x1FFFus, 0x34uy)
    bus.Read(0x0000us) |> should equal 0x12uy
    bus.Read(0x1FFFus) |> should equal 0x34uy

[<Fact>]
let ``PpuBus CHR-ROM はパターンテーブルへの書き込みを無視する`` () =
    let chr = Array.init 0x2000 (fun i -> byte i)
    let bus = PpuBus(chr, Horizontal)
    bus.Write(0x0001us, 0xFFuy)
    bus.Read(0x0001us) |> should equal 0x01uy // 元の値のまま

[<Fact>]
let ``PpuBus CHR-ROM はパターンテーブルのデータを読む`` () =
    let chr = Array.init 0x2000 (fun i -> byte i)
    let bus = PpuBus(chr, Horizontal)
    bus.Read(0x0000us) |> should equal 0x00uy
    bus.Read(0x00FFus) |> should equal 0xFFuy

[<Fact>]
let ``PpuBus CHR の長さが 2 の累乗でなくても、はみ出した番地は長さで割った余りに折り返す`` () =
    let chr = Array.init 0x3000 (fun i -> byte (i >>> 8))
    let bus = PpuBus(chr, Horizontal)
    bus.SetChrBanks(Array.create 8 0x3400)
    bus.Read(0x0005us) |> should equal 0x04uy

[<Fact>]
let ``PpuBus ChrProtected を立てて戻すと、折り返しはそのときの CHR の長さに従う`` () =
    let chr = Array.init 0x8000 (fun i -> byte (i >>> 8))
    let bus = PpuBus(chr, Horizontal)
    bus.SetChrBanks(Array.create 8 0x2000)
    bus.Read(0x0005us) |> should equal 0x20uy
    bus.ChrProtected <- true
    bus.Read(0x0005us) |> should equal 0x01uy
    bus.ChrProtected <- false
    bus.Read(0x0005us) |> should equal 0x20uy

// ntSrc の値は、0 以上なら CHR-ROM のバイト位置、負なら内蔵 CIRAM のバンク（-1 が 0、-2 が 1）

[<Fact>]
let ``NT source off（既定）は $2000 read/write が memory 直行`` () =
    let bus = PpuBus([||], Horizontal)
    bus.Write(0x2000us, 0x42uy)
    bus.Read(0x2000us) |> should equal 0x42uy
    // Horizontal なので $2000 と $2400 は同じバンク
    bus.Read(0x2400us) |> should equal 0x42uy

[<Fact>]
let ``NT source CIRAM: slot ごと bank0/1 を直指定（mirror非依存）`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetNtSources([| -1; -2; -1; -2 |])
    bus.Write(0x2000us, 0x11uy) // slot0 → bank0
    bus.Write(0x2400us, 0x22uy) // slot1 → bank1
    bus.Read(0x2000us) |> should equal 0x11uy
    bus.Read(0x2400us) |> should equal 0x22uy
    // slot2 は slot0 と同じバンク。Horizontal のミラーなら別のバンクになる
    bus.Read(0x2800us) |> should equal 0x11uy
    bus.Read(0x2C00us) |> should equal 0x22uy

[<Fact>]
let ``NT source CHR-ROM: NT read が CHR-ROM を返し write は無視（read-only）`` () =
    let chr = Array.init 0x2000 (fun i -> byte (i &&& 0xFF))
    let bus = PpuBus(chr, Horizontal)
    bus.SetNtSources([| 0x400; -1; -1; -1 |]) // slot0 → CHR-ROM offset 0x400
    bus.Read(0x2000us) |> should equal chr.[0x400] // a&0x3FF=0
    bus.Read(0x2005us) |> should equal chr.[0x405]
    bus.Write(0x2005us, 0xFFuy) // CHR-ROM なので無視
    bus.Read(0x2005us) |> should equal chr.[0x405]

[<Fact>]
let ``NT source on でも $3F00 パレットは memory 経路（混ぜない）`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetNtSources([| 0x400; -1; -1; -1 |])
    bus.Write(0x3F01us, 0x2Auy)
    bus.Read(0x3F01us) |> should equal 0x2Auy

[<Fact>]
let ``NT source ClearNtSources で memory 直行へ戻る`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetNtSources([| 0x400; -1; -1; -1 |])
    bus.ClearNtSources()
    bus.Write(0x2000us, 0x55uy)
    bus.Read(0x2000us) |> should equal 0x55uy

[<Fact>]
let ``NT source fill(-4): tile 域は fillTile・attr 域($3C0+)は fillAttr・write 無視`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetFill(0x2Auy, 0x55uy) // 属性の 0x55 は、4 つの象限とも 1
    bus.SetNtSources([| -4; -1; -1; -1 |]) // slot0 = fill
    bus.Read(0x2000us) |> should equal 0x2Auy // tile 域先頭
    bus.Read(0x23BFus) |> should equal 0x2Auy // tile 域末尾（960B）
    bus.Read(0x23C0us) |> should equal 0x55uy // 属性域先頭
    bus.Read(0x23FFus) |> should equal 0x55uy // 属性域末尾
    bus.Write(0x2000us, 0xFFuy) // 無視
    bus.Read(0x2000us) |> should equal 0x2Auy

[<Fact>]
let ``NT source ExRAM(-3): 常に 0 を返し write は無視`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetNtSources([| -3; -1; -1; -1 |]) // slot0 = ExRAM-as-NT
    bus.Read(0x2000us) |> should equal 0uy
    bus.Read(0x23C0us) |> should equal 0uy
    bus.Write(0x2000us, 0xFFuy) // 無視
    bus.Read(0x2000us) |> should equal 0uy

[<Fact>]
let ``NT source 混在: fill/ExRAM 隣に CIRAM slot が生きる（-1/-2 の r/w 不変）`` () =
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetFill(0x11uy, 0x00uy)
    bus.SetNtSources([| -4; -1; -3; -2 |]) // fill / CIRAM0 / ExRAM / CIRAM1
    bus.Write(0x2400us, 0x22uy) // slot1 = CIRAM0
    bus.Write(0x2C00us, 0x33uy) // slot3 = CIRAM1
    bus.Read(0x2000us) |> should equal 0x11uy // fill
    bus.Read(0x2400us) |> should equal 0x22uy // CIRAM0 read/write 不変
    bus.Read(0x2800us) |> should equal 0uy // ExRAM
    bus.Read(0x2C00us) |> should equal 0x33uy // CIRAM1

[<Fact>]
let ``ExGraphics: 既定 false・SetExGraphics で toggle`` () =
    let bus = PpuBus([||], Horizontal)
    bus.ExGraphics |> should equal false
    bus.SetExGraphics(true, Array.zeroCreate 1024)
    bus.ExGraphics |> should equal true
    bus.SetExGraphics(false, Array.empty)
    bus.ExGraphics |> should equal false

[<Fact>]
let ``ExRamAttr: v の下位10bit で ExRAM 属性 byte を引く（NT 内で wrap）`` () =
    let ex = Array.zeroCreate<byte> 1024
    ex.[5] <- 0xABuy
    ex.[959] <- 0xCDuy
    let bus = PpuBus(Array.init 0x2000 (fun i -> byte i), Horizontal)
    bus.SetExGraphics(true, ex)
    bus.ExRamAttr 0x2005us |> should equal 0xABuy // v&0x3FF=5
    bus.ExRamAttr 0x2405us |> should equal 0xABuy // $2405 も NT 内 offset 5 に wrap
    bus.ExRamAttr(uint16 (0x2000 + 959)) |> should equal 0xCDuy

[<Fact>]
let ``ExAttrPattern: addr=(exBank<<12)|(tileIdx<<4)|(plane<<3)|row で CHR 直結`` () =
    // chr[i] = i&0xFF なので、返る値は位置の下 8 bit
    let chr = Array.init 0x40000 (fun i -> byte i) // 256KB
    let bus = PpuBus(chr, Horizontal)
    // exBank=2 / tileIdx=1 / row=3 / plane=1 → 0x201B
    bus.ExAttrPattern(0x02uy, 1uy, 3, 1) |> should equal 0x1Buy
    // plane=0 → 0x2013
    bus.ExAttrPattern(0x02uy, 1uy, 3, 0) |> should equal 0x13uy

[<Fact>]
let ``ExAttrPattern: exByte 上位2bit(palette)は bank に影響しない（&0x3F）`` () =
    let chr = Array.init 0x40000 (fun i -> byte i)
    let bus = PpuBus(chr, Horizontal)
    // 0xC2 はパレット 3 とバンク 2
    bus.ExAttrPattern(0xC2uy, 1uy, 3, 1) |> should equal 0x1Buy

[<Fact>]
let ``FetchBgTiles は 256 より短い spread でも、引く添字が収まれば埋める`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> 16
    let pal = Array.zeroCreate<byte> 16
    let spread = [| 0x0100010001000100UL |]
    bus.FetchBgTiles(0, 0us, 0, 1, spread, colorBit, pal) |> should equal 2us
    let row = [| 0uy; 3uy; 0uy; 3uy; 0uy; 3uy; 0uy; 3uy |]
    colorBit |> should equal (Array.append row row)

[<Fact>]
let ``FetchBgTiles は空の範囲なら表に触れずに v0 を返す`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SuppressA12 <- true

    bus.FetchBgTiles(
        0,
        0x1234us,
        1,
        0,
        Unchecked.defaultof<uint64[]>,
        Unchecked.defaultof<byte[]>,
        Unchecked.defaultof<byte[]>
    )
    |> should equal 0x1234us

[<Fact>]
let ``FetchBgTiles は範囲があって spread が null なら NullReferenceException`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> 8
    let pal = Array.zeroCreate<byte> 8

    (fun () ->
        bus.FetchBgTiles(0, 0us, 0, 0, Unchecked.defaultof<uint64[]>, colorBit, pal)
        |> ignore)
    |> should throw typeof<System.NullReferenceException>

[<Fact>]
let ``FetchBgTiles は colorBit が足りないタイルで ArgumentOutOfRangeException、その手前のタイルは埋める`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> 12
    let pal = Array.zeroCreate<byte> 16
    let spread = [| 0x0101010101010101UL |]

    (fun () -> bus.FetchBgTiles(0, 0us, 0, 1, spread, colorBit, pal) |> ignore)
    |> should throw typeof<System.ArgumentOutOfRangeException>

    colorBit
    |> should equal (Array.append (Array.create 8 3uy) (Array.zeroCreate 4))

[<Fact>]
let ``FetchBgTiles は pal が足りないタイルで、colorBit を書いてから ArgumentOutOfRangeException`` () =
    let bus = PpuBus(Array.zeroCreate 0x2000, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> 16
    let pal = Array.zeroCreate<byte> 8
    let spread = [| 0x0101010101010101UL |]

    (fun () -> bus.FetchBgTiles(0, 0us, 0, 1, spread, colorBit, pal) |> ignore)
    |> should throw typeof<System.ArgumentOutOfRangeException>

    colorBit |> should equal (Array.create 16 3uy)

let private tileBus () =
    let chr = Array.zeroCreate<byte> 0x2000

    for t in 0..255 do
        for r in 0..7 do
            chr.[t * 16 + r] <- byte t

    let bus = PpuBus(chr, Horizontal)
    bus.SuppressA12 <- true
    bus

let private fetchFirstTile (bus: PpuBus) (v: uint16) : byte =
    let colorBit = Array.zeroCreate<byte> 8
    let pal = Array.zeroCreate<byte> 8
    let spread = Array.init 256 uint64
    bus.FetchBgTiles(0, v, 0, 0, spread, colorBit, pal) |> ignore
    colorBit.[0]

[<Fact>]
let ``FetchBgTiles はネームテーブルへの書き込みのあと新しいタイルを読む`` () =
    let bus = tileBus ()
    bus.Write(0x2000us, 5uy)
    fetchFirstTile bus 0us |> should equal 5uy
    bus.Write(0x2000us, 9uy)
    fetchFirstTile bus 0us |> should equal 9uy

[<Fact>]
let ``FetchBgTiles はバンク指定の書き込みのあと新しいタイルを読む`` () =
    let bus = tileBus ()
    bus.Write(0x2000us, 5uy)
    fetchFirstTile bus 0us |> should equal 5uy
    bus.SetNtSources [| -1; -2; -1; -2 |]
    bus.Write(0x2000us, 9uy)
    bus.ClearNtSources()
    fetchFirstTile bus 0us |> should equal 9uy

[<Fact>]
let ``FetchBgTiles はミラーの切り替えのあと新しい割り当てで読む`` () =
    let bus = tileBus ()
    bus.Write(0x2000us, 5uy)
    bus.Write(0x2800us, 7uy)
    fetchFirstTile bus 0x400us |> should equal 5uy
    bus.SetMirror Vertical
    fetchFirstTile bus 0x400us |> should equal 7uy

[<Fact>]
let ``FetchBgTiles は VRAM の読み込みのあと新しいタイルを読む`` () =
    let bus = tileBus ()
    bus.Write(0x2000us, 5uy)
    fetchFirstTile bus 0us |> should equal 5uy
    let vram = Array.zeroCreate<byte> 2048
    vram.[0] <- 9uy
    bus.LoadVram vram
    fetchFirstTile bus 0us |> should equal 9uy

let private spread8 =
    Array.init 256 (fun b ->
        let mutable x = 0UL

        for i in 0..7 do
            x <- x ||| (uint64 ((b >>> (7 - i)) &&& 1) <<< (i * 8))

        x)

// 1 タイルずつ Read で読んだときの答え
let private readTiles (bus: PpuBus) (bgBase: int) (v0: int) (first: int) (last: int) (colorBit: byte[]) (pal: byte[]) =
    let mutable v = v0

    for tile in first..last do
        let name = int (bus.Read(uint16 (0x2000 ||| (v &&& 0xFFF))))

        let attr =
            int (bus.Read(uint16 (0x23C0 ||| (v &&& 0xC00) ||| ((v >>> 4) &&& 0x38) ||| ((v >>> 2) &&& 7))))

        let p = (attr >>> (((v >>> 4) &&& 4) ||| (v &&& 2))) &&& 3
        let row = bgBase ||| (name <<< 4) ||| ((v >>> 12) &&& 7)
        let lo = int (bus.Read(uint16 row))
        let hi = int (bus.Read(uint16 (row ||| 8)))

        for x in 0..7 do
            let bit = 7 - x
            colorBit.[tile * 8 + x] <- byte (((lo >>> bit) &&& 1) ||| (((hi >>> bit) &&& 1) <<< 1))
            pal.[tile * 8 + x] <- byte p

        v <-
            if v &&& 0x1F = 0x1F then
                (v &&& ~~~0x1F) ^^^ 0x400
            else
                v + 1

    uint16 v

[<Theory>]
[<InlineData(0x2000, 0)>]
[<InlineData(0x20000, 0)>]
[<InlineData(0x20000, 0x10)>]
[<InlineData(0x6000, 0)>]
[<InlineData(0x200, 0)>]
let ``FetchBgTiles は 1 タイルずつ Read した結果と同じ`` (chrSize: int) (bankShift: int) =
    let rnd = System.Random(27)
    let chr = Array.zeroCreate<byte> chrSize
    rnd.NextBytes chr
    let bus = PpuBus(chr, Horizontal)
    bus.SuppressA12 <- true
    let vram = Array.zeroCreate<byte> 2048
    rnd.NextBytes vram
    bus.LoadVram vram

    for n in 1..400 do
        if n % 5 = 0 then
            // 2 つに 1 つは CHR の長さを超えるバンク
            bus.SetChrBanks(Array.init 8 (fun _ -> rnd.Next(0, 256) * 0x400 + bankShift))

        if n % 7 = 0 then
            bus.Write(uint16 (0x2000 + rnd.Next 0x1000), byte (rnd.Next 256))

        if n % 50 = 0 then
            bus.SetMirror(if n % 100 = 0 then Horizontal else Vertical)

        let first = rnd.Next(0, 33)
        let last = rnd.Next(first, 33)
        let v = rnd.Next 0x8000
        let bgBase = rnd.Next 2 * 0x1000
        let fill = Array.create 264 0xAAuy
        let expectedBits, expectedPal = Array.copy fill, Array.copy fill
        let colorBit, pal = Array.copy fill, Array.copy fill
        let expected = readTiles bus bgBase v first last expectedBits expectedPal

        bus.FetchBgTiles(bgBase, uint16 v, first, last, spread8, colorBit, pal)
        |> should equal expected

        colorBit |> should equal expectedBits
        pal |> should equal expectedPal

[<Theory>]
[<InlineData(12, 16, 1)>]
[<InlineData(16, 8, 2)>]
let ``FetchBgTiles は 256 の spread でも、足りない表のタイルで止まるまでを埋める`` (bits: int) (pals: int) (filled: int) =
    let bus = PpuBus(Array.create 0x2000 0xFFuy, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> bits
    let pal = Array.create pals 9uy

    (fun () -> bus.FetchBgTiles(0, 0us, 0, 1, spread8, colorBit, pal) |> ignore)
    |> should throw typeof<System.ArgumentOutOfRangeException>

    colorBit
    |> should equal (Array.init bits (fun i -> if i < filled * 8 then 3uy else 0uy))

    pal |> should equal (Array.init pals (fun i -> if i < 8 then 0uy else 9uy))

// -0x20000000 は 8 倍すると桁があふれて 0 になる
[<Theory>]
[<InlineData(-1)>]
[<InlineData(-0x20000000)>]
let ``FetchBgTiles は負のタイルから始めると ArgumentOutOfRangeException で、何も書かない`` (first: int) =
    let bus = PpuBus(Array.create 0x2000 0xFFuy, Horizontal)
    bus.SuppressA12 <- true
    let colorBit = Array.zeroCreate<byte> 264
    let pal = Array.zeroCreate<byte> 264

    (fun () -> bus.FetchBgTiles(0, 0us, first, 1, spread8, colorBit, pal) |> ignore)
    |> should throw typeof<System.ArgumentOutOfRangeException>

    colorBit |> should equal (Array.zeroCreate<byte> 264)
    pal |> should equal (Array.zeroCreate<byte> 264)

let private randomBus (rnd: System.Random) (chrRom: bool) : PpuBus =
    let chr = Array.zeroCreate<byte> (if chrRom then 0x8000 else 0)
    rnd.NextBytes chr
    let bus = PpuBus(chr, Horizontal)
    bus.SuppressA12 <- true

    if not chrRom then
        for a in 0..0x1FFF do
            bus.Write(uint16 a, byte (rnd.Next 256))

    for a in 0x2000..0x2FFF do
        bus.Write(uint16 a, byte (rnd.Next 256))

    bus

let private disturb (rnd: System.Random) (bus: PpuBus) (chrRom: bool) : unit =
    match rnd.Next 24 with
    | 0 when chrRom -> bus.SetChrBanks(Array.init 8 (fun _ -> rnd.Next 32 * 0x400))
    | 0 -> bus.Write(uint16 (rnd.Next 0x2000), byte (rnd.Next 256))
    | 1 -> bus.SetMirror([| Horizontal; Vertical; SingleScreenLower; SingleScreenUpper |].[rnd.Next 4])
    | 2 ->
        let vram = Array.zeroCreate<byte> 2048
        rnd.NextBytes vram
        bus.LoadVram vram
    | 3 ->
        bus.ChrProtected <- true
        bus.ChrProtected <- false
    | n when n < 10 -> bus.Write(uint16 (0x23C0 + rnd.Next 4 * 0x400 + rnd.Next 64), byte (rnd.Next 256))
    | n when n < 16 -> bus.Write(uint16 (0x2000 + rnd.Next 0x1000), byte (rnd.Next 256))
    | n when n < 18 ->
        let column = 0x2000 + rnd.Next 4 * 0x400 + rnd.Next 32

        for y in 0..29 do
            bus.Write(uint16 (column + y * 32), byte (rnd.Next 256))
    | _ -> ()

[<Theory>]
[<InlineData(true, 1)>]
[<InlineData(true, 2)>]
[<InlineData(false, 3)>]
[<InlineData(false, 4)>]
let ``控えた背景の行は、どこを書き換えても 1 タイルずつ読んだ行と同じ`` (chrRom: bool) (seed: int) =
    let rnd = System.Random seed
    let bus = randomBus rnd chrRom
    let colorBit, pal = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let bits, pals = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let frame = Array.zeroCreate<uint32> 61440
    let drawn = Array.create 240 Array.empty<byte>
    let mutable kept = 0
    let mutable v = 0

    for n in 1..60000 do
        disturb rnd bus chrRom

        if rnd.Next 4 = 0 then
            v <- rnd.Next 0x8000
        elif rnd.Next 3 = 0 then
            v <- v ^^^ rnd.Next 0x20
        elif rnd.Next 3 = 0 then
            v <- v ^^^ 0x400

        let bgBase = if rnd.Next 8 = 0 then 0x1000 else 0
        let fineX = rnd.Next 8 &&& rnd.Next 8
        let line = ((v &&& 0x3FF) >>> 5) % 12
        let expectedNext = readTiles bus bgBase v 0 32 bits pals

        let expected =
            Array.init 256 (fun x -> bits.[x + fineX] ||| (pals.[x + fineX] <<< 2))

        if bus.SameRow(line, bgBase, uint16 v, fineX, false) >= 0 then
            Assert.Equal<byte[]>(expected, drawn.[line])

        let at = bus.FetchBgRow(bgBase, uint16 v, spread8, colorBit, pal)
        Assert.Equal<byte[]>(expected, bus.BgRowPixels(at, fineX).ToArray())
        Assert.Equal(expectedNext, bus.BgRowNext at)

        if bus.KeepsLine(line, frame, at, fineX, false) then
            kept <- kept + 1
            Assert.Equal<byte[]>(expected, drawn.[line])

        drawn.[line] <- expected

    Assert.True(kept > 1000, $"{kept}")

[<Fact>]
let ``見えていないマスを書き換えても、同じ行と数える`` () =
    let bus = randomBus (System.Random 5) true
    bus.SetMirror Vertical
    let colorBit, pal = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let frame = Array.zeroCreate<uint32> 61440
    let at = bus.FetchBgRow(0, 0us, spread8, colorBit, pal)
    bus.KeepsLine(0, frame, at, 0, false) |> ignore
    bus.Write(0x2421us, bus.Read 0x2421us + 1uy)
    bus.Write(0x2401us, bus.Read 0x2401us + 1uy)
    Assert.Equal(at, bus.SameRow(0, 0, 0us, 0, false))
    bus.Write(0x2400us, bus.Read 0x2400us + 1uy)
    Assert.Equal(-1, bus.SameRow(0, 0, 0us, 0, false))

let private moveBank (bus: PpuBus) (slot: int) (bank: int) =
    let banks = bus.SnapshotChrBanks()
    banks.[slot] <- bank * 0x400
    bus.SetChrBanks banks

[<Fact>]
let ``行が使っていない絵のバンクが替わっても控えを使い、使っているバンクなら読み直す`` () =
    for used in 0..3 do
        for moved in 0..3 do
            let bus = randomBus (System.Random 6) true
            bus.SetMirror Vertical

            for a in 0x2000..0x2FFF do
                bus.Write(uint16 a, byte (used * 64 + a % 64))

            let colorBit, pal = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
            let frame = Array.zeroCreate<uint32> 61440
            let at = bus.FetchBgRow(0, 0us, spread8, colorBit, pal)
            bus.KeepsLine(0, frame, at, 0, false) |> ignore
            moveBank bus moved 20

            for _ in 1..2 do
                Assert.Equal((if moved = used then -1 else at), bus.SameRow(0, 0, 0us, 0, false))

            moveBank bus used 21
            Assert.Equal(-1, bus.SameRow(0, 0, 0us, 0, false))

[<Theory>]
[<InlineData(true, 1)>]
[<InlineData(true, 2)>]
[<InlineData(false, 3)>]
[<InlineData(false, 4)>]
let ``使う絵のバンクが偏った画面でも、控えた行は 1 タイルずつ読んだ行と同じ`` (chrRom: bool) (seed: int) =
    let rnd = System.Random seed
    let bus = randomBus rnd chrRom
    let count = if chrRom then 32 else 8

    let put (a: int) =
        let slot = if rnd.Next 200 = 0 then rnd.Next 4 else (a >>> 6) &&& 1
        bus.Write(uint16 a, byte (slot * 64 + rnd.Next 64))

    for table in 0..3 do
        for i in 0..0x3BF do
            put (0x2000 + table * 0x400 + i)

    let colorBit, pal = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let bits, pals = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let frame = Array.zeroCreate<uint32> 61440
    let mutable kept = 0
    let mutable v = 0

    for _ in 1..40000 do
        let mutable moved = false

        match rnd.Next 12 with
        | n when n < 5 ->
            moveBank bus (rnd.Next 8) (rnd.Next count)
            moved <- true
        | n when n < 8 -> put (0x2000 + rnd.Next 4 * 0x400 + rnd.Next 0x80)
        | 8 when not chrRom -> bus.Write(uint16 (rnd.Next 0x2000), byte (rnd.Next 256))
        | 9 when rnd.Next 8 = 0 -> bus.SetMirror([| Horizontal; Vertical |].[rnd.Next 2])
        | _ -> ()

        if rnd.Next 3 = 0 then
            v <- rnd.Next 0x80 ||| (rnd.Next 2 <<< 10) ||| (rnd.Next 2 <<< 12)

        let bgBase = if rnd.Next 16 = 0 then 0x1000 else 0
        readTiles bus bgBase v 0 32 bits pals |> ignore
        let expected = Array.init 256 (fun x -> bits.[x + 7] ||| (pals.[x + 7] <<< 2))
        let line = (v >>> 5) &&& 3 ||| ((v >>> 12) <<< 2)

        if bus.SameRow(line, bgBase, uint16 v, 7, false) >= 0 && moved then
            kept <- kept + 1

        let at = bus.FetchBgRow(bgBase, uint16 v, spread8, colorBit, pal)
        Assert.Equal<byte[]>(expected, bus.BgRowPixels(at, 7).ToArray())
        bus.KeepsLine(line, frame, at, 7, false) |> ignore

    Assert.True(kept > 1000, $"{kept}")

[<Fact>]
let ``バンクが元に戻ったあとでタイルが書き換わったら、使うバンクを調べ直す`` () =
    let bus = randomBus (System.Random 6) true
    bus.SetMirror Vertical

    for a in 0x2000..0x2FFF do
        bus.Write(uint16 a, byte (a % 64))

    let colorBit, pal = Array.zeroCreate<byte> 264, Array.zeroCreate<byte> 264
    let frame = Array.zeroCreate<uint32> 61440
    let home = bus.SnapshotChrBanks().[1] / 0x400
    let at = bus.FetchBgRow(0, 0us, spread8, colorBit, pal)
    bus.KeepsLine(0, frame, at, 0, false) |> ignore
    moveBank bus 1 20
    Assert.Equal(at, bus.SameRow(0, 0, 0us, 0, false))
    moveBank bus 1 home
    bus.Write(0x2000us, 70uy)
    let again = bus.FetchBgRow(0, 0us, spread8, colorBit, pal)
    bus.KeepsLine(0, frame, again, 0, false) |> ignore
    moveBank bus 1 21
    Assert.Equal(-1, bus.SameRow(0, 0, 0us, 0, false))
