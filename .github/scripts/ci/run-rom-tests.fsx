// FsNes.Core.Tests の Category=Rom を、組ごとに回す。
//
// 使い方（先に dotnet build src/FsNes.Core.Tests -c Release と fetch-test-roms.fsx）:
//   dotnet fsi .github/scripts/ci/run-rom-tests.fsx start     # 前の回の結果を消す。組を分けて回すときの最初
//   dotnet fsi .github/scripts/ci/run-rom-tests.fsx cpu       # 1 組だけ
//   dotnet fsi .github/scripts/ci/run-rom-tests.fsx finish    # start のあとに全部の組を回したかの確かめ
//   dotnet fsi .github/scripts/ci/run-rom-tests.fsx all       # start・全部の組・finish
//
// dotnet test は 0 本でも Skipped でも 0 で終わるので、trx を読んで赤にする。
#load "../../../tools/common.fsx"

open System
open System.Diagnostics
open System.IO
open System.Xml.Linq
open Common

let project = Path.Combine(root, "src", "FsNes.Core.Tests")

let results =
    match Environment.GetEnvironmentVariable "FSNES_ROM_TEST_RESULTS" with
    | null
    | "" -> Path.Combine(project, "TestResults", "rom")
    | dir -> Path.GetFullPath dir

let started = Path.Combine(results, "started")

// 組と、その試験の名前空間。どれにも入らない試験は finish が赤にする
let groups =
    [ "cpu", [ "Integration.Cpu."; "Golden." ]
      "ppu", [ "Integration.Ppu." ]
      "apu", [ "Integration.Apu." ]
      "mapper", [ "Integration.Mapper." ]
      "accuracycoin", [ "Integration.AccuracyCoin." ]
      "other",
      [ "Integration.Emulator."
        "Integration.Input."
        "Integration.TestRomPresenceTests."
        "Unit." ] ]

let usage = $"""start {String.Join(" ", List.map fst groups)} finish all"""

// 市販の ROM が要るので CI では回らない試験。ここに無い Skipped は赤にする
let allowedSkips =
    [ "FsNes.Core.Tests.Integration.Emulator.BattletoadsBootTests.Battletoads はステージ 1 の頭で固まらない"
      "FsNes.Core.Tests.Unit.Cartridge.HeaderOverrideTests.実 Doraemon は override で Vertical になる"
      "FsNes.Core.Tests.Unit.Cartridge.HeaderOverrideTests.実 Punch-Out(Gold) は override で mapper9 になる" ]

let ng (what: string) = eprintfn $"NG: {what}"

let trxOf (name: string) = Path.Combine(results, $"{name}.trx")

let runTests (name: string) (filter: string) =
    Directory.CreateDirectory results |> ignore
    File.Delete(trxOf name)

    exitCode
        "dotnet"
        [ "test"
          project
          "-c"
          "Release"
          "--no-build"
          "--filter"
          filter
          "--logger"
          $"trx;LogFileName={name}.trx"
          "--results-directory"
          results ]

type Trx =
    {
        Total: int
        Passed: int
        /// 試験の名前と結果
        Tests: (string * string) list
    }

let readTrx (name: string) =
    let path = trxOf name

    if not (File.Exists path) then
        failwith $"{name} の結果のファイルが無い"

    try
        let xml = XDocument.Load path

        let named (element: string) =
            xml.Descendants() |> Seq.filter (fun e -> e.Name.LocalName = element)

        let text (e: XElement) (name: string) = e.Attribute(XName.Get name).Value
        let counters = Seq.exactlyOne (named "Counters")

        { Total = int (text counters "total")
          Passed = int (text counters "passed")
          Tests = [ for t in named "UnitTestResult" -> text t "testName", text t "outcome" ] }
    with e ->
        failwith $"{name} の結果を読めない: {e.Message}"

let runGroup (group: string) (namespaces: string list) =
    let any =
        String.Join("|", [ for ns in namespaces -> $"FullyQualifiedName~FsNes.Core.Tests.{ns}" ])

    let clock = Stopwatch.StartNew()
    let code = runTests group $"Category=Rom&({any})"
    let took = int clock.Elapsed.TotalSeconds
    let trx = readTrx group

    let allowed, skipped =
        [ for name, outcome in trx.Tests do
              if outcome = "NotExecuted" then
                  name ]
        |> List.partition (fun name -> List.contains name allowedSkips)

    for name in allowed do
        printfn $"回していない（市販の ROM が要る）: {name}"

    for name in skipped do
        ng $"Skipped になった: {name}"

    let summary =
        $"{group}: 合格 {trx.Passed} / {trx.Total}（市販の ROM が要るもの {allowed.Length}）、{took} 秒"

    printfn $"{summary}"

    match Environment.GetEnvironmentVariable "GITHUB_STEP_SUMMARY" with
    | null
    | "" -> ()
    | path -> File.AppendAllText(path, $"- {summary}\n")

    if trx.Passed = 0 then
        failwith $"{group} の試験が 1 本も走っていない"

    if not skipped.IsEmpty || trx.Passed + allowed.Length <> trx.Total then
        failwith $"{group} に合格しなかった試験がある"

    if code <> 0 then
        failwith $"{group} の dotnet test が落ちた（exit {code}）"

let start () =
    if Directory.Exists results then
        Directory.Delete(results, true)

    Directory.CreateDirectory results |> ignore
    File.WriteAllText(started, "")

let finish () =
    if not (File.Exists started) then
        failwith "start していない。前の回の結果と見分けられない"

    File.Delete started

    let missing =
        [ for group, _ in groups do
              if not (File.Exists(trxOf group)) then
                  group ]

    for group in missing do
        ng $"{group} を回していない"

    let others =
        String.Join(
            "",
            [ for _, namespaces in groups do
                  for ns in namespaces -> $"&FullyQualifiedName!~FsNes.Core.Tests.{ns}" ]
        )

    let code = runTests "leftover" $"Category=Rom{others}"
    let left = readTrx "leftover"

    if left.Total <> 0 || not left.Tests.IsEmpty then
        ng $"どの組にも入っていない試験が {left.Total} 本ある"

    for name in left.Tests |> List.map fst |> List.distinct |> List.sort do
        ng $"どの組にも入っていない試験: {name}"

    if code <> 0 || not missing.IsEmpty || left.Total <> 0 || not left.Tests.IsEmpty then
        failwith "全部の組を確かめられなかった"

    printfn "全部の組を回した。どの組にも入っていない試験は無い"

/// 1 つ落ちても、残りを最後まで回す
let all () =
    start ()

    let steps =
        [ for group, namespaces in groups -> group, (fun () -> runGroup group namespaces) ]
        @ [ "finish", finish ]

    let failed =
        [ for name, step in steps do
              try
                  step ()
              with e ->
                  ng e.Message
                  name ]

    if not failed.IsEmpty then
        failwith $"""落ちた組: {String.Join(" ", failed)}"""

main (fun () ->
    try
        match arguments [] [] |> snd with
        | [ "start" ] -> start ()
        | [ "finish" ] -> finish ()
        | [ "all" ] -> all ()
        | [ name ] ->
            match List.tryFind (fst >> (=) name) groups with
            | Some(group, namespaces) -> runGroup group namespaces
            | None -> failwith $"知らない組: {name}（{usage}）"
        | _ -> failwith $"組の名前が 1 つ要る（{usage}）"

        0
    with e ->
        ng e.Message
        1)
