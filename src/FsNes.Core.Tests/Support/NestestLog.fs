module FsNes.Core.Tests.Support.NestestLog

open System
open FsNes.Core.Cpu

type CpuSnapshot =
    { PC: uint16
      A: byte
      X: byte
      Y: byte
      P: byte
      SP: byte
      Cycles: uint64 }

module CpuSnapshot =
    let format (s: CpuSnapshot) =
        sprintf "%04X A:%02X X:%02X Y:%02X P:%02X SP:%02X CYC:%d" s.PC s.A s.X s.Y s.P s.SP s.Cycles

    let fromState (state: CpuState) =
        { PC = state.PC
          A = state.A
          X = state.X
          Y = state.Y
          P = state.P
          SP = state.SP
          Cycles = uint64 state.Cycles }

    let tryParseLine (line: string) =
        let trimmed = line.Trim()

        if trimmed.Length < 20 then
            None
        else
            try
                let pc = Convert.ToUInt16(trimmed.[0..3], 16)
                let aIndex = trimmed.IndexOf("A:", StringComparison.Ordinal)

                if aIndex < 0 then
                    None
                else
                    let tail = trimmed.[aIndex..]
                    let parts = tail.Split(' ', StringSplitOptions.RemoveEmptyEntries)

                    if parts.Length < 6 then
                        None
                    else
                        let parseField (prefix: string) =
                            parts
                            |> Array.tryFind (fun p -> p.StartsWith(prefix, StringComparison.Ordinal))
                            |> Option.map (fun p -> p.[prefix.Length ..])

                        match
                            parseField "A:",
                            parseField "X:",
                            parseField "Y:",
                            parseField "P:",
                            parseField "SP:",
                            parseField "CYC:"
                        with
                        | Some a, Some x, Some y, Some p, Some sp, Some cyc ->
                            Some
                                { PC = pc
                                  A = Convert.ToByte(a, 16)
                                  X = Convert.ToByte(x, 16)
                                  Y = Convert.ToByte(y, 16)
                                  P = Convert.ToByte(p, 16)
                                  SP = Convert.ToByte(sp, 16)
                                  Cycles = Convert.ToUInt64(cyc) }
                        | _ -> None
            with
            | :? FormatException -> None
            | :? OverflowException -> None

module NestestLogLoader =
    type ParseResult =
        { Snapshots: CpuSnapshot list
          SkippedLines: (int * string) list }

    let loadSnapshots (lines: string[]) =
        let snapshots = ResizeArray<CpuSnapshot>()
        let skipped = ResizeArray<int * string>()

        lines
        |> Array.iteri (fun i line ->
            match CpuSnapshot.tryParseLine line with
            | Some snapshot -> snapshots.Add snapshot
            | None when System.String.IsNullOrWhiteSpace line -> ()
            | None -> skipped.Add(i + 1, line))

        { Snapshots = snapshots |> Seq.toList
          SkippedLines = skipped |> Seq.toList }
