module FsNes.Core.Tests.Support.TestBusState

open FsNes.Core.Bus
open FsNes.Core.Cartridge
open FsNes.Core.Cpu
open FsNes.Core.Mapper
open FsNes.Core.Ppu

/// CPU 単体テスト用の BusState ハーネス（PPU 同期なし・RAM + PRG のみ）
[<NoComparison; NoEquality>]
type TestHarness =
    { mutable Ctx: CpuStepContext
      PrgRom: byte[] }

module TestHarness =

    let create (cpu: CpuState) : TestHarness =
        // 共有したまま step すると CpuState.initial が壊れるので写す
        let cpu = CpuState.clone cpu
        let prg = Array.zeroCreate<byte> 0x8000
        let ppu = PpuState.create ()
        let ppuBus = PpuBus([||], Horizontal)

        let cart =
            { Header =
                { Mapper = 0
                  PrgBanks = 2
                  ChrBanks = 0
                  Mirror = Horizontal
                  HasBattery = false
                  HasTrainer = false
                  Submapper = None }
              PrgRom = prg
              ChrRom = [||]
              PrgRam = Array.zeroCreate<byte> 8192 }

        let bus = Bus.create cart Nrom ppu ppuBus

        { Ctx = CpuStepContext.create cpu bus
          PrgRom = prg }

    let writeMem (h: TestHarness) (address: uint16) (value: byte) =
        match address with
        | a when a < 0x2000us -> h.Ctx.Bus.Ram.[int (a &&& 0x7FFus)] <- value
        | a when a >= 0x8000us -> h.PrgRom.[int (a - 0x8000us)] <- value
        | _ -> ()

    let readMem (h: TestHarness) (address: uint16) : byte =
        match address with
        | a when a < 0x2000us -> h.Ctx.Bus.Ram.[int (a &&& 0x7FFus)]
        | a when a >= 0x8000us -> h.PrgRom.[int (a - 0x8000us)]
        | _ -> 0uy

    let stackByte (h: TestHarness) (sp: byte) = readMem h (0x0100us + uint16 sp)

    let setVector (h: TestHarness) (vector: uint16) (target: uint16) =
        writeMem h vector (byte target)
        writeMem h (vector + 1us) (byte (target >>> 8))

    let writeProgram (h: TestHarness) (address: uint16) (bytes: byte[]) =
        bytes |> Array.iteri (fun i b -> writeMem h (address + uint16 i) b)

    let stepHarness (h: TestHarness) =
        match Cpu.stepContext h.Ctx with
        | ValueNone -> Ok h.Ctx.Cpu
        | ValueSome e -> Error e

    let step (program: byte[]) (state: CpuState) =
        let h = create state
        writeProgram h state.PC program
        stepHarness h

    let stepWith (setup: TestHarness -> unit) (program: byte[]) (state: CpuState) =
        let h = create state
        writeProgram h state.PC program
        setup h
        stepHarness h
