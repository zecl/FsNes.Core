// ネイティブ Core の CPU ステップトレースを吐く（Fable-JS 側 TraceJs.fs と diff する golden）。
// 使い方: dotnet fsi trace-native.fsx <rom> <steps> <out> [--nestest]
//   --nestest = nestest 自動実行モード（PC=$C000）で開始する。
// 事前に: dotnet build src/FsNes.Core -c Debug
#r "../../src/FsNes.Core/bin/Debug/net11.0/FsNes.Core.dll"

open FsNes.Core.Emulator

let argv =
    System.Environment.GetCommandLineArgs()
    |> Array.skipWhile (fun a -> not (a.EndsWith ".fsx"))

let romPath = argv.[1]
let steps = int argv.[2]
let outPath = argv.[3]
let nestest = argv |> Array.contains "--nestest"

let bytes = System.IO.File.ReadAllBytes romPath

match NesMachine.loadRomBytes bytes with
| Error e -> printfn "load error: %A" e
| Ok m0 ->
    let mutable m = if nestest then NesMachine.enterNestestAutoMode m0 else m0
    let sb = System.Text.StringBuilder()
    let mutable i = 0
    let mutable stop = false

    while i < steps && not stop do
        let c = NesMachine.cpu m

        sb
            .Append(sprintf "PC=%04X A=%02X X=%02X Y=%02X P=%02X SP=%02X CYC=%d" c.PC c.A c.X c.Y c.P c.SP (uint64 c.Cycles))
            .Append('\n')
        |> ignore

        match NesMachine.step m with
        | Ok m' -> m <- m'
        | Error e ->
            sb.Append(sprintf "STEP ERROR at %d: %A" i e).Append('\n') |> ignore
            stop <- true

        i <- i + 1

    System.IO.File.WriteAllText(outPath, sb.ToString())
    printfn "wrote %d lines -> %s" i outPath
