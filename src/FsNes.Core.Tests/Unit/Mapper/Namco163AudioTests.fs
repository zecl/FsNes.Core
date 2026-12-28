module FsNes.Core.Tests.Unit.Mapper.Namco163AudioTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// 出典: https://www.nesdev.org/wiki/Namco_163_audio 。15 CPU サイクルごとに 1 ch を更新し、出力は (sample-8)*volume

/// ch8 だけを鳴らす状態。波形は sample(j)=j&0xF、freq=0x10000 / len=64 / offset=0 / volume=1
let private craftedSingleChannel () : Namco163AudioFull =
    let ram = Array.zeroCreate<byte> 128

    for k in 0..31 do
        ram.[k] <- byte ((((2 * k + 1) &&& 0xF) <<< 4) ||| ((2 * k) &&& 0xF))

    ram.[0x78] <- 0x00uy // freqLo
    ram.[0x7A] <- 0x00uy // freqMid
    ram.[0x7C] <- 0xC1uy // freqHi=1(→freq=0x10000) + len bits: 256-(0xC1&0xFC)=256-0xC0=64
    ram.[0x7E] <- 0x00uy // waveAddr offset=0
    ram.[0x7F] <- 0x01uy // volume=1 + C=0(count=1)

    { SoundRam = ram
      SoundAddr = 0uy
      AutoInc = false
      UpdateChannel = 7 // ch8 を次に更新
      UpdateTimer = 1 // 次の1 tick で更新発火
      ChannelOut = Array.zeroCreate 8
      SoundDisable = false }

[<Fact>]
let ``addr port auto-inc: 連続 write が $00 から昇順に格納・addr++`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy // addr=$00 + auto-inc(bit7)
    a.WriteData 0x11uy // ram[$00]=0x11, addr→$01
    a.WriteData 0x22uy // ram[$01]=0x22, addr→$02
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x00] |> should equal 0x11uy
    snap.SoundRam.[0x01] |> should equal 0x22uy
    snap.SoundAddr |> should equal 0x02uy

[<Fact>]
let ``addr port auto-inc 無効: 同 addr に上書き（addr 不変）`` () =
    let a = Namco163Audio()
    a.SetAddr 0x05uy // addr=$05・auto-inc なし
    a.WriteData 0xAAuy
    a.WriteData 0xBBuy // 同じ $05 に上書き
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x05] |> should equal 0xBBuy
    snap.SoundAddr |> should equal 0x05uy

[<Fact>]
let ``data read: auto-inc で addr++・値を返す`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy // auto-inc
    a.WriteData 0x37uy // ram[$00]=0x37, addr→$01
    a.SetAddr 0x80uy // addr を $00 に戻す（auto-inc 維持）
    a.ReadData() |> should equal 0x37uy // ram[$00]
    a.FullSnapshot().SoundAddr |> should equal 0x01uy // read で addr++

[<Fact>]
let ``addr port は $7F で停止（wrap しない）`` () =
    let a = Namco163Audio()
    a.SetAddr 0xFFuy // addr=$7F + auto-inc
    a.WriteData 0x99uy // ram[$7F]=0x99, addr は $7F 停止（wrap なし）
    a.WriteData 0xAAuy // ram[$7F]=0xAA（同じ $7F・停止）
    let snap = a.FullSnapshot()
    snap.SoundRam.[0x7F] |> should equal 0xAAuy
    snap.SoundAddr |> should equal 0x7Fuy

[<Fact>]
let ``PeekData は auto-inc しない（デバッガ用・副作用なし）`` () =
    let a = Namco163Audio()
    a.SetAddr 0x80uy
    a.WriteData 0x5Auy // ram[$00]=0x5A, addr→$01
    a.SetAddr 0x80uy // addr=$00
    a.PeekData() |> should equal 0x5Auy
    a.FullSnapshot().SoundAddr |> should equal 0x00uy // Peek は addr 不変

[<Fact>]
let ``ch8 更新: 15cyc 待たず UpdateTimer=1 で1 tick 発火し out=(sample-8)*vol`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // timer 1→0→更新
    let snap = a.FullSnapshot()
    // phase=0x10000 → sample=wave[1]=1。out=(1-8)*1=-7
    snap.ChannelOut.[7] |> should equal -7
    // phase の書き戻し: $7D が上位、$7B が中位
    snap.SoundRam.[0x7D] |> should equal 0x01uy
    snap.SoundRam.[0x7B] |> should equal 0x00uy

[<Fact>]
let ``ch8 更新: 2 回目の更新で sample が1つ進む`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // 更新1: out=-7 / phase=0x10000

    for _ in 1..15 do
        a.TickCpuCycle()

    // phase=0x20000 → sample=wave[2]=2。out=(2-8)*1=-6
    a.FullSnapshot().ChannelOut.[7] |> should equal -6

[<Fact>]
let ``sound disable(true) は Level=0（active ch あっても無音）`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())
    a.TickCpuCycle() // ch8 更新（out=-7）
    a.Level |> should not' (equal 0) // disable 前は非0
    a.SetSoundDisable true
    a.Level |> should equal 0 // disable で 0

[<Fact>]
let ``active数 2 で全 ch の音量が 0 なら Level は 0`` () =
    let ram = Array.zeroCreate<byte> 128
    ram.[0x7F] <- 0x10uy // C=1 → count=2（ch8+ch7 有効・ch8 vol=0）

    let full: Namco163AudioFull =
        { SoundRam = ram
          SoundAddr = 0uy
          AutoInc = false
          UpdateChannel = 7
          UpdateTimer = 1
          ChannelOut = Array.zeroCreate 8
          SoundDisable = false }

    let a = Namco163Audio()
    a.Restore full

    for _ in 1..30 do
        a.TickCpuCycle()

    a.Level |> should equal 0 // 全 ch vol=0 → 和0÷2=0

[<Fact>]
let ``FullSnapshot/Restore は全フィールドを往復する`` () =
    let a = Namco163Audio()
    a.Restore(craftedSingleChannel ())

    for _ in 1..20 do
        a.TickCpuCycle()

    let snap = a.FullSnapshot()
    let b = Namco163Audio()
    b.Restore snap
    b.FullSnapshot() |> should equal snap

[<Fact>]
let ``空の配列を Restore しても落ちず、長さは 128 / 8 のまま`` () =
    let a = Namco163Audio()

    a.Restore
        { a.FullSnapshot() with
            SoundRam = [||]
            ChannelOut = [||] }

    let s = a.FullSnapshot()
    s.SoundRam.Length |> should equal 128
    s.ChannelOut.Length |> should equal 8
