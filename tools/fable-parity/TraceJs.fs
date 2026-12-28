/// Fable で JS にした Core の CPU ステップトレースを吐く（trace-native.fsx の golden と diff する）。
/// 使い方: node tools/fable-parity/build/TraceJs.js <rom> <steps> <out> [--nestest]
/// 事前に: dotnet fable tools/fable-parity -o tools/fable-parity/build
module FsNes.Tools.TraceJs

open Fable.Core
open FsNes.Core.Emulator
open FsNes.Tools.NodeJs

[<Emit("String($0)")>]
let private text (value: 'a) : string = jsNative

let private trace (first: NesMachine) (steps: int) : ResizeArray<string> =
    let lines = ResizeArray<string>()
    let mutable machine = first
    let mutable i = 0

    while i < steps do
        let c = NesMachine.cpu machine

        lines.Add(
            $"PC={hex c.PC 4} A={hex c.A 2} X={hex c.X 2} Y={hex c.Y 2} P={hex c.P 2} SP={hex c.SP 2} CYC={text c.Cycles}"
        )

        match NesMachine.step machine with
        | Ok next ->
            machine <- next
            i <- i + 1
        | Error e ->
            lines.Add $"STEP ERROR at {i}: {string e}"
            i <- steps

    lines

let private main (args: string[]) =
    match NesMachine.loadRomBytes (readBytes args[0]) with
    | Error e ->
        printfn $"load error: {string e}"
        exit 1
    | Ok machine ->
        let first =
            if Array.contains "--nestest" args then
                NesMachine.enterNestestAutoMode machine
            else
                machine

        let lines = trace first (int args[1])
        writeLines args[2] lines
        printfn $"wrote {lines.Count} lines -> {args[2]}"

main (argv ())
