namespace FsNes.Core.Cpu

module StepOver =

    [<Literal>]
    let JsrOpcode = 0x20uy

    type Outcome =
        | Completed of CpuState
        | Exhausted of CpuState

    [<Literal>]
    let MaxSteps = 200_000

    let plan (peek: uint16 -> byte) (cpu: CpuState) : (uint16 * byte) option =
        if peek cpu.PC = JsrOpcode then
            Some(cpu.PC + 3us, cpu.SP)
        else
            None

    let shouldStop (returnPc: uint16) (entrySp: byte) (cpu: CpuState) : bool = cpu.PC = returnPc && cpu.SP >= entrySp

    let run
        (peek: uint16 -> byte)
        (step: unit -> Result<CpuState, 'e>)
        (start: CpuState)
        (maxSteps: int)
        : Result<Outcome, 'e> =
        match plan peek start with
        | None ->
            match step () with
            | Ok cpu -> Ok(Completed cpu)
            | Error e -> Error e
        | Some(returnPc, entrySp) ->
            let rec loop remaining last =
                if remaining <= 0 then
                    Ok(Exhausted last)
                else
                    match step () with
                    | Error e -> Error e
                    | Ok cpu ->
                        if shouldStop returnPc entrySp cpu then
                            Ok(Completed cpu)
                        else
                            loop (remaining - 1) cpu

            loop maxSteps start
