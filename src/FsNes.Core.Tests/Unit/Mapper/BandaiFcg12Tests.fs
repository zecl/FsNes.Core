module FsNes.Core.Tests.Unit.Mapper.BandaiFcg12Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// レジスタは submapper 4（FCG-1/2）が $6000-$7FFF、submapper 5（LZ93D50）が $8000-$FFFF にある

[<Fact>]
let ``Fcg12: $6008 で PRG バンク・$6009 で mirror が効く（$6000 帯）`` () =
    let s = BandaiFcg.write BandaiFcg.initialFcg12 0x6008us 0x05uy
    s.Prg16 |> should equal 5
    let s2 = BandaiFcg.write BandaiFcg.initialFcg12 0x6009us 0x01uy // mirror=Horizontal
    BandaiFcg.mirror s2 |> should equal FsNes.Core.Ppu.Horizontal

[<Fact>]
let ``Fcg12: $6000-$6007 で CHR 1KB バンクが効く`` () =
    let s = BandaiFcg.write BandaiFcg.initialFcg12 0x6003us 0x2Auy // slot3 = bank 0x2A
    s.Chr.[3] |> should equal 0x2A

[<Fact>]
let ``Fcg12: $8000-$FFFF write は無視される（帯外＝banking 不変）`` () =
    let s = BandaiFcg.write BandaiFcg.initialFcg12 0x8008us 0x07uy
    s.Prg16 |> should equal 0
    let s2 = BandaiFcg.write BandaiFcg.initialFcg12 0x8000us 0x33uy
    s2.Chr.[0] |> should equal 0

[<Fact>]
let ``sub5(Lz93d50): $6000-$7FFF write は無視される（帯外・sub5 は $8000 帯）`` () =
    let s = BandaiFcg.write BandaiFcg.initial 0x6008us 0x05uy
    s.Prg16 |> should equal 0
    let s2 = BandaiFcg.write BandaiFcg.initial 0x6000us 0x33uy
    s2.Chr.[0] |> should equal 0

[<Fact>]
let ``sub5(Lz93d50): $8000 帯の write は効く`` () =
    let s = BandaiFcg.write BandaiFcg.initial 0x8008us 0x05uy
    s.Prg16 |> should equal 5
