module FsNes.Core.Tests.Unit.Ppu.PpuOamBusTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Ppu

// 描画中の $2004 は、PPU がそのドットで扱っている値を返す。
// 出典: https://github.com/100thCoin/AccuracyCoin の `$2004 Stress Test` の注釈（並びの規則と、341 ドットの実測）

[<Literal>]
let private Line = 0x80

let private at (oam: int list) (scanline: int) (dot: int) : PpuState =
    let ppu = PpuState.create ()

    oam
    |> List.iteri (fun i v -> ppu.Oam.[i] <- byte (if i &&& 3 = 2 then v &&& 0xE3 else v))

    ppu.Mask <- 0x18uy
    ppu.Scanline <- scanline
    ppu.Cycle <- dot
    ppu

let private line (oam: int list) : int list =
    [ for dot in 0..340 -> int (PpuSprites.oamOnBus (at oam Line dot)) ]

let private down (step: int) (from: int) (last: int) =
    [ for i in 0 .. (from - last) / step -> from - i * step ]

let private twice = List.collect (fun v -> [ v; v ])

let private before (held: int) = List.collect (fun v -> [ v; held ])

let private fetched =
    List.chunkBySize 4
    >> List.collect (fun s -> List.truncate 3 s @ List.replicate 5 s.[3])

let private cleared = List.replicate 64 0xFF

[<Fact>]
let ``2 体しか出ない行は、OAM の終わりまで見たあと、置き場の次の席を読む`` () =
    let picked = [ 0x7F; 0x7E; 0x61; 0x7C; 0x7B; 0x7A; 0x61; 0x78 ]

    let expected =
        [ 0x7F ]
        @ cleared
        @ twice (down 4 0xFF 0x83)
        @ twice picked
        @ twice (down 4 0x77 0x03)
        @ before 0x03 (down 4 0xFF 0x9B)
        @ fetched (picked @ [ 0x03 ] @ List.replicate 23 0xFF)
        @ List.replicate 20 0x7F

    line (down 1 0xFF 0) |> should equal expected

[<Fact>]
let ``8 体そろった行は、置き場の先頭を読みながら、番地が斜めに進む`` () =
    let eight =
        [ for i in 0..7 do
              yield! [ 0x80 - i; i; i <<< 5; 0xFF - i * 0x11 ] ]

    let slanted =
        [ for i in 0..31 ->
              let v = i * 4 + i % 4
              if i % 4 = 2 then v &&& 0xE3 else v ]

    let expected =
        [ 0x7F ]
        @ cleared
        @ twice eight
        @ before 0x80 slanted
        @ before 0x80 [ 0x80; 0x81; 0x82; 0x80 ]
        @ before 0x80 [ 0x84..4..0xDC ]
        @ before 0x80 [ 0x80; 0x7F; 0x7E; 0x7D; 0x7C ]
        @ fetched eight
        @ List.replicate 20 0x80

    line (eight @ [ 0..0xDF ]) |> should equal expected

[<Theory>]
[<InlineData(100, 0x08uy, true)>]
[<InlineData(239, 0x10uy, true)>]
[<InlineData(100, 0x00uy, false)>]
[<InlineData(240, 0x18uy, false)>]
[<InlineData(261, 0x18uy, false)>]
let ``置き換わるのは、描画が有効な見える行だけ`` (scanline: int, mask: byte, expected: bool) =
    let ppu = at [] scanline 30
    ppu.Mask <- mask
    PpuSprites.drivesOamBus ppu |> should equal expected

[<Fact>]
let ``選び始める番地は、ドット 65 の OAMADDR`` () =
    let ppu = at [ 1..8 ] Line 65
    ppu.OamAddr <- 4uy
    PpuSprites.oamOnBus ppu |> should equal 5uy

[<Fact>]
let ``ライン 0 のドット 0 は、ライン 239 で選んだ 0 番を読む`` () =
    let oam = List.replicate 4 0xFF @ [ 238; 1; 0; 8 ] @ List.replicate 248 0xFF
    PpuSprites.oamOnBus (at oam 0 0) |> should equal 238uy
