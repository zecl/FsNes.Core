module FsNes.Core.Tests.Golden.NestestTests

open Xunit
open FsUnit.Xunit
open FsNes.Core.Tests.Support.NestestLog
open FsNes.Core.Tests.Support.NestestRunner

[<Literal>]
let NestestInstructionCount = 8991

[<Fact; Trait("Category", "Rom")>]
let ``nestest CPU log は全命令で golden と一致する`` () =
    let expected = NestestRunner.loadExpectedSnapshots ()
    expected.Length |> should equal NestestInstructionCount

    let result = NestestRunner.run NestestInstructionCount

    result.Error |> should equal None
    result.Snapshots.Length |> should equal NestestInstructionCount

    let mismatches =
        List.zip expected result.Snapshots
        |> List.mapi (fun i (exp, act) -> i, exp, act)
        |> List.choose (fun (i, exp, act) -> if exp = act then None else Some(i, exp, act))

    match mismatches with
    | [] -> ()
    | (i, exp, act) :: _ ->
        let msg =
            sprintf
                "Line %d mismatch (total mismatches: %d).\nExpected: %s\nActual:   %s"
                (i + 1)
                mismatches.Length
                (CpuSnapshot.format exp)
                (CpuSnapshot.format act)

        failwith msg

[<Fact; Trait("Category", "Rom")>]
let ``nestest full trace line は golden と byte-for-byte で一致する`` () : unit =
    let expectedLines = System.IO.File.ReadAllLines(NestestRunner.nestestLogPath ())
    expectedLines.Length |> should equal NestestInstructionCount

    let actual = NestestRunner.runTraceLines NestestInstructionCount
    actual.Length |> should equal NestestInstructionCount

    let mismatch =
        Seq.zip expectedLines actual
        |> Seq.mapi (fun i (e, a) -> i, e, a)
        |> Seq.tryFind (fun (_, e, a) -> e <> a)

    match mismatch with
    | None -> ()
    | Some(i, e, a) -> failwith (sprintf "Line %d byte mismatch.\nExpected: %s\nActual:   %s" (i + 1) e a)
