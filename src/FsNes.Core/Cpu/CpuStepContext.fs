namespace FsNes.Core.Cpu

open FsNes.Core.Bus

[<NoComparison; NoEquality>]
type CpuStepContext =
    { mutable Cpu: CpuState
      mutable Bus: BusState
      Resolution: AddressResolution
      mutable LastOpcode: byte }

module CpuStepContext =

    let create (cpu: CpuState) (bus: BusState) : CpuStepContext =
        bus.HaltedCpu <- cpu

        { Cpu = cpu
          Bus = bus
          Resolution = { Address = 0us; ExtraCycles = 0 }
          LastOpcode = 0uy }

    let withCpu cpu ctx =
        ctx.Bus.HaltedCpu <- cpu
        { ctx with Cpu = cpu }

    let withBus (bus: BusState) ctx =
        bus.HaltedCpu <- ctx.Cpu
        { ctx with Bus = bus }
