// CI の fable-parity job と同じ突合を、手元で 1 つのコマンドで回す。ROM とフレーム数は CI とそろえる。
// 使い方: dotnet fsi tools/fable-parity/run-parity.fsx
#load "../common.fsx"

open System
open System.IO
open Common

Environment.CurrentDirectory <- root

let fp = "tools/fable-parity"
let rom = "samples/test-roms/nestest.nes"

let dotnet (args: string) =
    run "dotnet" (List.ofArray (args.Split ' '))

let node (args: string) =
    run "node" (List.ofArray (args.Split ' '))

let check (label: string) (a: string) (b: string) =
    let x = File.ReadAllLines $"{fp}/{a}"
    let y = File.ReadAllLines $"{fp}/{b}"

    if x = y then
        printfn $"  ✓ {label}: MATCH"
        true
    else
        printfn $"  ✗ {label}: DIVERGE（{x.Length} 行 / {y.Length} 行）"

        let at i (lines: string[]) =
            if i < lines.Length then lines[i] else "（行が無い）"

        Seq.init (max x.Length y.Length) (fun i -> i, at i x, at i y)
        |> Seq.filter (fun (_, l, r) -> l <> r)
        |> Seq.truncate 3
        |> Seq.iter (fun (i, l, r) -> printfn $"    {i + 1} 行目\n    < {l}\n    > {r}")

        false

main (fun () ->
    if not (File.Exists rom) then
        failwith $"✗ nestest ROM が無い: {rom}（先に dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest）"

    printfn "== [1/7] tools + dependencies restore =="
    dotnet "tool restore"
    dotnet $"restore {fp}/Parity.fsproj"

    printfn "== [2/7] Build Core (native) =="
    dotnet "build src/FsNes.Core --no-restore"

    printfn "== [3/7] stackwrap ROM 生成 =="
    dotnet $"fsi {fp}/make-stackwrap-rom.fsx {fp}/stackwrap.nes"
    dotnet $"fsi {fp}/make-ppudata-rom.fsx {fp}/ppudata.nes"
    dotnet $"fsi {fp}/make-pagecross-jsr-rom.fsx {fp}/pagecross-jsr.nes"

    printfn "== [4/7] native golden traces 生成 =="
    dotnet $"fsi {fp}/trace-native.fsx {rom} 9000 {fp}/native.trace.txt --nestest"
    dotnet $"fsi {fp}/trace-native.fsx {fp}/stackwrap.nes 60 {fp}/native-sw.trace.txt"
    dotnet $"fsi {fp}/trace-native.fsx {fp}/ppudata.nes 16400 {fp}/native-pd.trace.txt"
    dotnet $"fsi {fp}/trace-native.fsx {fp}/pagecross-jsr.nes 60 {fp}/native-pj.trace.txt"
    dotnet $"fsi {fp}/trace-frames-native.fsx {rom} 300 {fp}/native-f.trace.txt"
    dotnet $"fsi {fp}/savestate-native.fsx save {rom} 300 {fp}/native.state.json {fp}/native-state.trace.txt"

    // --noCache が無いと、Fable のキャッシュが壊れたときに CPU を使わないまま止まる
    printfn "== [5/7] Core を JS へ transpile (Fable) =="
    dotnet $"fable {fp} -o {fp}/build --noCache"

    printfn "== [6/7] CRC32 .NET==JS parity =="
    node $"{fp}/build/Crc32Parity.js"

    printfn "== [7/7] JS traces 生成 + 突合 =="
    node $"{fp}/build/TraceJs.js {rom} 9000 {fp}/js.trace.txt --nestest"
    node $"{fp}/build/TraceJs.js {fp}/stackwrap.nes 60 {fp}/js-sw.trace.txt"
    node $"{fp}/build/TraceJs.js {fp}/ppudata.nes 16400 {fp}/js-pd.trace.txt"
    node $"{fp}/build/TraceJs.js {fp}/pagecross-jsr.nes 60 {fp}/js-pj.trace.txt"
    node $"{fp}/build/TraceFrames.js {rom} 300 {fp}/js-f.trace.txt"
    node $"{fp}/build/SaveStateJs.js {rom} {fp}/native.state.json {fp}/js.state.json {fp}/js-state.trace.txt"
    dotnet $"fsi {fp}/savestate-native.fsx load {rom} {fp}/js.state.json {fp}/native-state2.trace.txt"

    printfn "--- parity 結果 ---"

    let results =
        [ check "nestest CPU (9000)" "native.trace.txt" "js.trace.txt"
          check "stackwrap (60)" "native-sw.trace.txt" "js-sw.trace.txt"
          check "ppudata (16400)" "native-pd.trace.txt" "js-pd.trace.txt"
          check "pagecross-jsr (60)" "native-pj.trace.txt" "js-pj.trace.txt"
          check "frame-hash (300)" "native-f.trace.txt" "js-f.trace.txt"
          check "savestate native->JS (60)" "native-state.trace.txt" "js-state.trace.txt"
          check "savestate JS->native (60)" "native-state.trace.txt" "native-state2.trace.txt" ]

    if List.contains false results then
        printfn "✗ fable-parity: DIVERGE あり（最初のずれ行の PC を samples/test-roms/nestest.log で引く）"
        1
    else
        printfn "✓ fable-parity: 全チェック MATCH（native == Fable-JS）"
        0)
