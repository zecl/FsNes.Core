module FsNes.Core.Tests.Integration.Mapper.Mapper1RmwConsecutiveWriteTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Cartridge
open FsNes.Core.Mapper
open FsNes.Core.Ppu
open FsNes.Core.Bus
open FsNes.Core.Cpu

// 出典: NESdev MMC1。連続したサイクルの書き込みは 2 回目から無視される。RMW 命令では元の値だけが届く。

/// $8000 に code を置く。$9000 の 0x01 は、INC の 1 回目（0x01）と 2 回目（0x02）のどちらが届いたかを bit0 で見分けるため。
let private mkMmc1Bus (code: byte list) : BusState =
    let prg = Array.zeroCreate<byte> 0x8000
    code |> List.iteri (fun i b -> prg.[i] <- b)
    prg.[0x1000] <- 0x01uy // $9000（PRG mode 3 初期状態で $8000 窓の +0x1000）

    let cart =
        { Header =
            { Mapper = 1
              PrgBanks = 2
              ChrBanks = 0
              Mirror = Horizontal
              HasBattery = false
              HasTrainer = false
              Submapper = None }
          PrgRom = prg
          ChrRom = [||]
          PrgRam = Array.zeroCreate<byte> 8192 }

    let mapper = Mapper.create cart |> Option.get
    let ppu = PpuState.create ()
    let ppuBus = PpuBus([||], Horizontal)
    Bus.create cart mapper ppu ppuBus

let private runFrom (bus: BusState) (n: int) : CpuStepContext =
    let cpu = { CpuState.initial with PC = 0x8000us }

    [ 1..n ]
    |> List.fold
        (fun ctx _ ->
            match Cpu.stepContext ctx with
            | ValueNone -> ctx
            | ValueSome e -> failwithf "unexpected error: %A" e)
        (CpuStepContext.create cpu bus)

let private mmc1 (ctx: CpuStepContext) : Mapper1.State =
    match ctx.Bus.Mapper with
    | Mmc1 s -> s
    | other -> failwithf "expected Mmc1, got %A" other

[<Fact>]
let ``RMW-to-$8000+ は連続サイクルの 2 回目を無視し 1 回目（素の値）だけをシフトインする`` () =
    // INC $9000: 0x01 を読み、0x01、0x02 の順に書く
    let s = mmc1 (runFrom (mkMmc1Bus [ 0xEEuy; 0x00uy; 0x90uy ]) 1)
    s.ShiftCount |> should equal 1
    // 届いたのが 1 回目なら 0x10、2 回目なら 0x00
    s.ShiftReg |> should equal 0x10uy

[<Fact>]
let ``RAM への RMW 直後の $8000 write は無視されない`` () =
    let code =
        [ 0xEEuy
          0x00uy
          0x03uy // INC $0300
          0xA9uy
          0x01uy // LDA #$01
          0x8Duy
          0x00uy
          0x80uy ] // STA $8000

    let s = mmc1 (runFrom (mkMmc1Bus code) 3)
    s.ShiftCount |> should equal 1
    s.ShiftReg |> should equal 0x10uy
