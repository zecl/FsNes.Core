module FsNes.Core.Tests.Unit.Mapper.Mapper48Tests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Mapper
open FsNes.Core.Cartridge
open FsNes.Core.Ppu
open FsNes.Core.Emulator

// Taito TC0690（mapper 48）。banking は mapper 33 と同じで、違いは decode（addr&0xE003）、$E000 bit6 のミラー、$C000-$C003 の IRQ。
// 出典: NESdev INES_Mapper_048

let private mkCart () =
    let prg = Array.zeroCreate<byte> (32 * 0x2000)

    for b in 0..31 do
        prg.[b * 0x2000] <- byte b

    { Header =
        { Mapper = 48
          PrgBanks = 16
          ChrBanks = 32
          Mirror = Vertical
          HasBattery = false
          HasTrainer = false
          Submapper = None }
      PrgRom = prg
      ChrRom = Array.zeroCreate (32 * 0x2000)
      PrgRam = Array.zeroCreate 0 }

let private create () = (Mapper.create (mkCart ())).Value

[<Fact>]
let ``mapper 48 は TaitoTc0690 として生成される`` () =
    match create () with
    | TaitoTc0690 _ -> ()
    | other -> failwithf "mapper 48 が TaitoTc0690 に解決されない: %A" other

[<Fact>]
let ``$8000 / $8001 が 8KB 可変、$C000 / $E000 窓は最終 2 バンク固定`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 5uy
    let st = Mapper.cpuWrite st cart 0x8001us 9uy
    Mapper.cpuRead st cart 0x8000us |> should equal 5uy
    Mapper.cpuRead st cart 0xA000us |> should equal 9uy
    Mapper.cpuRead st cart 0xC000us |> should equal 30uy
    Mapper.cpuRead st cart 0xE000us |> should equal 31uy

[<Fact>]
let ``$C000 への書き込みは PRG を変えない（33 なら $8000 に化ける）`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0xC000us 4uy
    Mapper.cpuRead st cart 0x8000us |> should equal 0uy

[<Fact>]
let ``ミラーは $E000 bit6。$8000 bit6 では変わらない`` () =
    let cart = mkCart ()
    let st = create ()

    Mapper.currentMirror (Mapper.cpuWrite st cart 0xE000us 0x40uy) cart
    |> should equal Horizontal

    Mapper.currentMirror (Mapper.cpuWrite st cart 0x8000us 0x40uy) cart
    |> should equal Vertical

[<Fact>]
let ``$C000 のラッチは反転して入る`` () =
    let irq = Mmc3Irq()
    Mapper.applyIrqWrite (create ()) irq 0xC000us 0xFEuy
    irq.Snapshot().Latch |> should equal 1

[<Fact>]
let ``$C001 で次のクロックにリロード、$C002 で有効、$C003 で無効とライン解除`` () =
    let irq = Mmc3Irq()
    let st = create ()
    Mapper.applyIrqWrite st irq 0xC000us 0xFFuy // latch = 0
    Mapper.applyIrqWrite st irq 0xC001us 0uy
    Mapper.applyIrqWrite st irq 0xC002us 0uy
    irq.Snapshot().ReloadPending |> should equal true
    irq.Snapshot().Enabled |> should equal true
    Mapper.applyIrqWrite st irq 0xC003us 0uy
    irq.Snapshot().Enabled |> should equal false
    irq.Pending |> should equal false

[<Fact>]
let ``PPU のパターンフェッチの A12 で IRQ カウンタが回る`` () =
    let cart = mkCart ()
    let m = NesMachine.fromCartridge cart (Mapper.create cart).Value
    let irq = NesMachine.mmc3Irq m
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC000us 0xFCuy // latch = 3
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC001us 0uy
    let pb = NesMachine.ppuBus m
    pb.SuppressA12 <- false
    irq.TickPpuMany 10
    pb.Read 0x1000us |> ignore
    irq.Snapshot().Counter |> should equal 3

// IRQ は MMC3 の発火から約 4 CPU サイクル遅れる。出典: NESdev INES_Mapper_048

let private mkCartSub (mapper: int) (sub: int option) =
    { mkCart () with
        Header =
            { (mkCart ()).Header with
                Mapper = mapper
                Submapper = sub } }

/// latch 0・有効にして A12 を 1 回立ち上げ、MMC3 の IRQ を発火させた machine を返す。
let private triggered (cart: Cartridge) =
    let m = NesMachine.fromCartridge cart (Mapper.create cart).Value
    let irq = NesMachine.mmc3Irq m
    let st = NesMachine.mapper m

    if cart.Header.Mapper = 48 then
        Mapper.applyIrqWrite st irq 0xC000us 0xFFuy
        Mapper.applyIrqWrite st irq 0xC001us 0uy
        Mapper.applyIrqWrite st irq 0xC002us 0uy
    else
        Mapper.applyIrqWrite st irq 0xC000us 0uy
        Mapper.applyIrqWrite st irq 0xC001us 0uy
        Mapper.applyIrqWrite st irq 0xE001us 0uy

    let pb = NesMachine.ppuBus m
    pb.SuppressA12 <- false
    irq.TickPpuMany 10
    pb.Read 0x1000us |> ignore
    m, irq

let private tick (irq: Mmc3Irq) n =
    for _ in 1..n do
        irq.TickCpuCycle()

[<Fact>]
let ``48 の IRQ は発火から 4 CPU サイクル後に立つ`` () =
    let _, irq = triggered (mkCartSub 48 None)
    irq.Pending |> should equal false
    tick irq 3
    irq.Pending |> should equal false
    tick irq 1
    irq.Pending |> should equal true

[<Fact>]
let ``48 の遅延は submapper に関係なく 4 CPU サイクル`` () =
    let _, irq = triggered (mkCartSub 48 (Some 1))
    tick irq 3
    irq.Pending |> should equal false
    tick irq 1
    irq.Pending |> should equal true

[<Fact>]
let ``MMC3（4）は遅延なしですぐ立つ`` () =
    let _, irq = triggered (mkCartSub 4 None)
    irq.Pending |> should equal true

[<Fact>]
let ``遅延の途中の $C000 の ack では遅延は止まらない`` () =
    let m, irq = triggered (mkCartSub 48 None)
    tick irq 1
    Mapper.applyIrqWrite (NesMachine.mapper m) irq 0xC000us 0xFFuy
    tick irq 3
    irq.Pending |> should equal true

[<Fact>]
let ``Bus の CPU サイクルで遅延が数えられる`` () =
    let m, irq = triggered (mkCartSub 48 None)
    irq.Pending |> should equal false
    // PRG は 0 埋め（BRK 7 サイクル）。1 命令で 4 サイクルを越えて立つ。描画は off で A12 は動かない。
    // Bus の 2 か所の刻みのどちらかが抜けて半分の速さになると、1 命令では立たない。
    let mutable mm = m

    let step () =
        match NesMachine.step mm with
        | Ok n -> mm <- n
        | Error e -> failwithf "%A" e

    step ()
    irq.Pending |> should equal true

[<Fact>]
let ``アクセスの無い CPU サイクルでも遅延が数えられる`` () =
    // PRG を NOP（2 サイクルのうち 1 つはアクセスの無いサイクル）で埋める。BRK は全サイクルでアクセスするので、
    // アクセスの無いサイクルの刻みが抜けても上のテストは緑のまま。1 命令 = 2 サイクルではまだ、2 命令 = 4 で立つ。
    let cart =
        { mkCartSub 48 None with
            PrgRom = Array.create (32 * 0x2000) 0xEAuy }

    let m, irq = triggered cart
    let mutable mm = m

    let step () =
        match NesMachine.step mm with
        | Ok n -> mm <- n
        | Error e -> failwithf "%A" e

    step ()
    irq.Pending |> should equal false
    step ()
    irq.Pending |> should equal true

[<Fact>]
let ``save state を往復しても遅延の残りが残る`` () =
    let cart = mkCartSub 48 None
    let m, irq = triggered cart
    tick irq 2

    match SaveState.applyDto (NesMachine.fromCartridge cart (Mapper.create cart).Value) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded ->
        let irq2 = NesMachine.mmc3Irq loaded
        tick irq2 1
        irq2.Pending |> should equal false
        tick irq2 1
        irq2.Pending |> should equal true

[<Fact>]
let ``save state を往復しても TaitoTc0690 の banking とミラーが残る`` () =
    let cart = mkCart ()
    let st = Mapper.cpuWrite (create ()) cart 0x8000us 5uy
    let st = Mapper.cpuWrite st cart 0xA002us 77uy
    let st = Mapper.cpuWrite st cart 0xE000us 0x40uy
    let m = NesMachine.fromCartridge cart st

    match SaveState.applyDto (NesMachine.fromCartridge cart (create ())) (SaveState.toDto m) with
    | Error e -> failwith e
    | Ok loaded ->
        match NesMachine.mapper loaded with
        | TaitoTc0690 s ->
            s.Prg.[0] |> should equal 5uy
            s.Chr1K.[2] |> should equal 77uy
            s.Mirror |> should equal Horizontal
        | other -> failwithf "TaitoTc0690 でなくなった: %A" other
