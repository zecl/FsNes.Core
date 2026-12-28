module FsNes.Core.Tests.Unit.Mapper.CycleIrqAdvanceTests

open System
open Xunit
open FsNes.Core.Mapper

[<NoComparison; NoEquality>]
type private Probe =
    { Tick: unit -> unit
      Advance: int -> unit
      Quiet: unit -> int
      Pending: unit -> bool
      Snap: unit -> string }

let private check (name: string) (make: Random -> (unit -> Probe)) =
    let rnd = Random(1234)

    for trial in 1..200 do
        let fresh = make rnd
        let a = fresh ()
        let b = fresh ()
        let q = a.Quiet()

        if q = Int32.MaxValue then
            for _ in 1..1000 do
                a.Tick()

            b.Advance 1000
            Assert.Equal($"{name} #{trial} {b.Snap()}", $"{name} #{trial} {a.Snap()}")
            Assert.False(a.Pending(), $"{name} #{trial}")
        else
            let k = rnd.Next(q + 1)

            for _ in 1..k do
                a.Tick()

            b.Advance k
            Assert.Equal($"{name} #{trial} q={q} k={k} {b.Snap()}", $"{name} #{trial} q={q} k={k} {a.Snap()}")

            for _ in 1 .. q - k do
                a.Tick()

            Assert.False(a.Pending(), $"{name} #{trial} q={q}: 黙っているはずの {q} サイクルで IRQ が立った")
            a.Tick()
            Assert.True(a.Pending(), $"{name} #{trial} q={q}: {q + 1} サイクル目に IRQ が立たない")

[<Fact>]
let ``Bandai: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "Bandai" (fun rnd ->
        let direct = rnd.Next 2 = 0

        let full: BandaiFcgIrqFull =
            { Reload = rnd.Next 0x10000
              Counter = rnd.Next 0x10000
              Enabled = rnd.Next 4 <> 0
              Pending = false }

        fun () ->
            let irq = BandaiFcgIrq(direct)
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``VRC4: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "VRC4" (fun rnd ->
        let full: VrcIrqFull =
            { Latch = byte (rnd.Next 256)
              Counter = byte (rnd.Next 256)
              Prescaler = 1 + rnd.Next 341
              Enabled = rnd.Next 4 <> 0
              CycleMode = rnd.Next 2 = 0
              AckEnable = rnd.Next 2 = 0
              Pending = false }

        fun () ->
            let irq = VrcIrq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``VRC3: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "VRC3" (fun rnd ->
        let full: Vrc3IrqFull =
            { Latch = rnd.Next 0x10000
              Counter = rnd.Next 0x10000
              Mode8 = rnd.Next 2 = 0
              Enabled = rnd.Next 4 <> 0
              AckEnable = rnd.Next 2 = 0
              Pending = false }

        fun () ->
            let irq = Vrc3Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``Jaleco: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "Jaleco" (fun rnd ->
        let full: JalecoSs88006IrqFull =
            { Reload = rnd.Next 0x10000
              Counter = rnd.Next 0x10000
              Enabled = rnd.Next 4 <> 0
              CounterMask = [| 0x000F; 0x00FF; 0x0FFF; 0xFFFF |].[rnd.Next 4]
              Pending = false }

        fun () ->
            let irq = JalecoSs88006Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``Irem: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "Irem" (fun rnd ->
        let full: IremH3001IrqFull =
            { Counter = (if rnd.Next 8 = 0 then 0 else rnd.Next 0x10000)
              Reload = rnd.Next 0x10000
              Enabled = rnd.Next 4 <> 0
              Pending = false }

        fun () ->
            let irq = IremH3001Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``Sunsoft3: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "Sunsoft3" (fun rnd ->
        let full: Sunsoft3IrqFull =
            { Counter = rnd.Next 0x10000
              Latch = rnd.Next 2 = 0
              Enabled = rnd.Next 4 <> 0
              Pending = false }

        fun () ->
            let irq = Sunsoft3Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``FME7: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "FME7" (fun rnd ->
        let full: Fme7IrqFull =
            { Counter = if rnd.Next 4 = 0 then rnd.Next 4 else rnd.Next 0x10000
              CounterEnabled = rnd.Next 4 <> 0
              IrqEnabled = rnd.Next 4 <> 0
              Pending = false }

        fun () ->
            let irq = Fme7Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })

[<Fact>]
let ``N163: 黙っているサイクル数ぶんまとめて進めた結果が、1 サイクルずつ回した結果と同じで、その次のサイクルで IRQ が立つ`` () =
    check "N163" (fun rnd ->
        let full: Namco163IrqFull =
            { Counter =
                if rnd.Next 4 = 0 then
                    0x7FFF - rnd.Next 4
                else
                    rnd.Next 0x8000
              Enabled = rnd.Next 4 <> 0
              Pending = false }

        fun () ->
            let irq = Namco163Irq()
            irq.Restore full

            { Tick = irq.TickCpuCycle
              Advance = irq.Advance
              Quiet = fun () -> irq.QuietCycles
              Pending = fun () -> irq.Pending
              Snap = fun () -> sprintf "%A" (irq.FullSnapshot()) })
