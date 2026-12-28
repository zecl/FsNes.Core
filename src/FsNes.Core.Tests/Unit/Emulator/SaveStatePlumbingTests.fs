module FsNes.Core.Tests.Unit.Emulator.SaveStatePlumbingTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Emulator

[<Fact>]
let ``Mmc3Irq FullSnapshot は 9 フィールドを読み Restore で戻せる`` () =
    let full: Mmc3IrqFull =
        { Latch = 0x42uy
          Counter = 0x30uy
          Enabled = true
          ReloadPending = true
          LastA12 = true
          Pending = true
          LowCycles = 5
          PendingFromSchedule = true
          DelayRemaining = 13 }

    let irq = Mmc3Irq()
    irq.Restore full
    irq.FullSnapshot() |> should equal full

[<Fact>]
let ``Mmc3Irq を操作した状態も snapshot→別インスタンス restore で一致`` () =
    let a = Mmc3Irq()
    a.SetLatch 0x7Fuy
    a.Enable()
    a.ScheduleReload()
    a.NotifyAddress 0x0000us // A12 low
    a.NotifyAddress 0x1000us // A12 rise（lowCycles 依存の分岐を通す）
    let snap = a.FullSnapshot()

    let b = Mmc3Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap

[<Fact>]
let ``PpuMemory VRAM/palette は snapshot→load で往復する`` () =
    let src = PpuMemory(Vertical)
    src.Write(0x2000us, 0xABuy) // VRAM 先頭
    src.Write(0x2ABCus, 0xCDuy) // VRAM 別位置
    src.Write(0x3F01us, 0x0Cuy) // palette
    let vram = src.SnapshotVram()
    let pal = src.SnapshotPalette()

    let dst = PpuMemory(Horizontal)
    dst.LoadVram vram
    dst.LoadPalette pal
    dst.SnapshotVram() |> should equal vram
    dst.SnapshotPalette() |> should equal pal
    dst.Read 0x2000us |> should equal 0xABuy
    dst.Read 0x3F01us |> should equal 0x0Cuy

[<Fact>]
let ``PpuMemory Mirror getter は SetMirror と往復する`` () =
    let mem = PpuMemory(Horizontal)
    mem.Mirror |> should equal Horizontal
    mem.SetMirror SingleScreenUpper
    mem.Mirror |> should equal SingleScreenUpper

[<Fact>]
let ``PpuBus CHR-RAM(chrData 長0) は snapshot→load で往復`` () =
    let src = PpuBus([||], Vertical)
    src.IsChrRam |> should equal true
    src.Write(0x0000us, 0x11uy)
    src.Write(0x1FFFus, 0x22uy)
    let chr = src.SnapshotChr()
    chr.Length |> should equal 8192

    let dst = PpuBus([||], Vertical)
    dst.LoadChr chr
    dst.Read 0x0000us |> should equal 0x11uy
    dst.Read 0x1FFFus |> should equal 0x22uy

[<Fact>]
let ``PpuBus CHR-ROM は動的でない＝SnapshotChr は空`` () =
    let bus = PpuBus(Array.zeroCreate<byte> 8192, Vertical)
    bus.IsChrRam |> should equal false
    bus.SnapshotChr() |> Array.isEmpty |> should equal true

[<Fact>]
let ``mapperToDto→mapperFromDto は各マッパーのバンク状態を往復する`` () =
    let cases: MapperState list =
        [ Nrom
          Uxrom { PrgBank = 3 }
          Axrom { Bank = 2 }
          Cnrom { ChrBank = 1 }
          Gxrom { PrgBank = 2; ChrBank = 3 }
          Colordreams { PrgBank = 1; ChrBank = 2 }
          Camerica { PrgBank = 5 }
          Vrc1
              { Prg8000 = 3
                PrgA000 = 5
                PrgC000 = 7
                Chr0 = 21
                Chr1 = 19
                Mirror = Horizontal } ]

    for m in cases do
        SaveState.mapperFromDto (SaveState.mapperToDto m) |> should equal m

[<Fact>]
let ``VRC6 は banking + cycle-IRQ + 拡張音源島を mapperToDto→mapperFromDto で往復する`` () =
    // 可変島は参照で比べる型なので、snapshot で比べる
    let audio = Vrc6Audio()
    audio.Write(0, 0, 0x9Fuy) // pulse1 M=1 vol=15
    audio.Write(0, 2, 0x80uy) // enable
    audio.Write(2, 0, 0x10uy) // saw rate=16
    audio.Write(2, 2, 0x80uy) // saw enable
    audio.Write(0, 3, 0x02uy) // freq-shift 16x
    audio.TickCpuCycle() // timer/accum を非初期値に進める

    let irq = VrcIrq()
    irq.SetLatch 0x42uy

    let m =
        Vrc6(
            { Prg16 = 3
              Prg8 = 7
              Chr = Array.init 8 id
              Banking = 0xB7uy },
            Vrc6.variantFor6 24,
            irq,
            audio
        )

    match SaveState.mapperFromDto (SaveState.mapperToDto m) with
    | Vrc6(s, v, irq', audio') ->
        s.Prg16 |> should equal 3
        s.Prg8 |> should equal 7
        s.Chr |> should equal (Array.init 8 id)
        s.Banking |> should equal 0xB7uy
        v.Mapper |> should equal 24
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
        audio'.FullSnapshot() |> should equal (audio.FullSnapshot())
    | other -> failwithf "expected Vrc6, got %A" other

[<Fact>]
let ``VRC3 は banking + 16bit cycle-IRQ 島を mapperToDto→mapperFromDto で往復する`` () =
    // 可変島は参照で比べる型なので、snapshot で比べる
    let irq = Vrc3Irq()
    irq.SetLatchNibble(0, 0xDuy)
    irq.SetLatchNibble(1, 0xCuy)
    irq.SetLatchNibble(2, 0xBuy)
    irq.SetLatchNibble(3, 0xAuy) // latch=0xABCD
    irq.SetControl 0x06uy // E=1 / M=1(8bit)
    irq.TickCpuCycle() // counter を非初期値に進める

    let m = Vrc3({ Prg16 = 5 }, irq)

    match SaveState.mapperFromDto (SaveState.mapperToDto m) with
    | Vrc3(s, irq') ->
        s.Prg16 |> should equal 5
        irq'.FullSnapshot() |> should equal (irq.FullSnapshot())
    | other -> failwithf "expected Vrc3, got %A" other
