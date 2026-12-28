module FsNes.Libretro.FSharp.Tests.ExportsTests

open System
open System.IO
open System.Reflection
open System.Runtime.InteropServices
open Xunit
open FsUnit.Xunit
open FsNes.Libretro.FSharp

[<Fact>]
let ``UnmanagedCallersOnly の EntryPoint は exports.txt と同じ 25 本`` () =
    let want =
        File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "exports.txt"))
        |> Array.map _.Trim()
        |> Array.filter (fun l -> l <> "")
        |> Array.sort

    let have =
        Assembly.Load("fsnes_core_libretro").GetTypes()
        |> Array.collect (fun t -> t.GetMethods(BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic))
        |> Array.choose (fun m -> m.GetCustomAttribute<UnmanagedCallersOnlyAttribute>() |> Option.ofObj)
        |> Array.map _.EntryPoint
        |> Array.sort

    want.Length |> should equal 25
    have |> should equal want

let private infoLines (key: string) =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "fsnes_core_libretro.info"))
    |> Array.filter _.StartsWith(key + " ")

[<Fact>]
let ``info の display_version は、コアが返す版と同じ`` () =
    infoLines "display_version"
    |> should equal [| $"display_version = \"{LibretroCore.Version}\"" |]

[<Fact>]
let ``info の corename と display_name は、コアが返す名前と同じ`` () =
    infoLines "corename" |> should equal [| $"corename = \"{LibretroCore.Name}\"" |]

    infoLines "display_name"
    |> should equal [| $"display_name = \"Nintendo - NES ({LibretroCore.Name})\"" |]
