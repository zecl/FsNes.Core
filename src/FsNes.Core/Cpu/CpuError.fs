namespace FsNes.Core.Cpu

type CpuError =
    | InvalidOpcode of byte
    | BusReadError of uint16
    | BusWriteError of uint16
