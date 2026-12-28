module FsNes.Core.Tests.Unit.Mapper.JalecoSs88006IrqTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper

// $F001 の bit1-3 で選んだ幅の低 N bit だけで counter が回り、その幅の外への borrow で発火する（0 では発火しない）。
// 出典: NESdev INES_Mapper_018

let private setReload (irq: JalecoSs88006Irq) (v: int) =
    irq.SetReloadNibble(0, byte (v &&& 0xF))
    irq.SetReloadNibble(1, byte ((v >>> 4) &&& 0xF))
    irq.SetReloadNibble(2, byte ((v >>> 8) &&& 0xF))
    irq.SetReloadNibble(3, byte ((v >>> 12) &&& 0xF))

let private started (reload: int) (control: byte) =
    let irq = JalecoSs88006Irq()
    setReload irq reload
    irq.Reload()
    irq.SetControl control
    irq

let private tick (irq: JalecoSs88006Irq) (n: int) =
    for _ in 1..n do
        irq.TickCpuCycle()

[<Fact>]
let ``reload は 4 nibble($E000-$E003)で 16bit を組み立てる`` () =
    let irq = JalecoSs88006Irq()
    setReload irq 0xBEEF
    irq.FullSnapshot().Reload |> should equal 0xBEEF

[<Fact>]
let ``$F000(reload)は reload を counter へコピーする`` () =
    let irq = JalecoSs88006Irq()
    setReload irq 0x1234
    irq.Reload()
    irq.FullSnapshot().Counter |> should equal 0x1234

[<Fact>]
let ``$F001 bit0=enable で計数開始する`` () =
    (started 0x0005 0x01uy).FullSnapshot().Enabled |> should equal true

[<Fact>]
let ``16bit mode: reload=N は N+1 tick 目の wrap で発火`` () =
    let irq = started 0x0002 0x01uy
    tick irq 2
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x0000
    tick irq 1
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``reload=0 は最初の tick の wrap で発火`` () =
    let irq = started 0x0000 0x01uy
    tick irq 1
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xFFFF

[<Fact>]
let ``4bit mode(bit3): $1232 は $1230 を経て $123F で発火し、高位は変わらない`` () =
    let irq = started 0x1232 0x09uy
    tick irq 2
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x1230
    tick irq 1
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0x123F

[<Fact>]
let ``8bit mode(bit2): 低8bit だけで回り高位保持`` () =
    let irq = started 0xAB02 0x05uy
    tick irq 2
    irq.Pending |> should equal false
    tick irq 1
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xABFF

[<Fact>]
let ``12bit mode(bit1): 低12bit だけで回り高位保持`` () =
    let irq = started 0xC002 0x03uy
    tick irq 2
    irq.Pending |> should equal false
    tick irq 1
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0xCFFF

[<Fact>]
let ``幅選択は高い bit 優先（bit3 と bit2 同時なら 4bit mode）`` () =
    let irq = started 0x0012 0x0Duy
    tick irq 3
    irq.Pending |> should equal true
    irq.FullSnapshot().Counter |> should equal 0x001F

[<Fact>]
let ``wrap のあとも数え続け、次の wrap でまた発火する`` () =
    let irq = started 0x0000 0x09uy
    tick irq 1
    irq.Pending |> should equal true
    irq.SetControl 0x09uy
    tick irq 15
    irq.Pending |> should equal false
    tick irq 1
    irq.Pending |> should equal true

[<Fact>]
let ``enable=0（disable）は counter を進めない`` () =
    let irq = started 0x0010 0x00uy
    tick irq 100
    irq.Pending |> should equal false
    irq.FullSnapshot().Counter |> should equal 0x10

[<Fact>]
let ``$F001 書込は pending を ack する`` () =
    let irq = started 0x0000 0x01uy
    tick irq 1
    irq.Pending |> should equal true
    irq.SetControl 0x01uy
    irq.Pending |> should equal false

[<Fact>]
let ``$F000(reload)書込も pending を ack する`` () =
    let irq = started 0x0000 0x01uy
    tick irq 1
    irq.Pending |> should equal true
    irq.Reload()
    irq.Pending |> should equal false

[<Fact>]
let ``FullSnapshot / Restore は往復する（幅も含む）`` () =
    let a = started 0xABCD 0x05uy
    tick a 2
    let snap = a.FullSnapshot()
    let b = JalecoSs88006Irq()
    b.Restore snap
    b.FullSnapshot() |> should equal snap
