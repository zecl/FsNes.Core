module FsNes.Libretro.FSharp.Tests.InputDescriptorsTests

#nowarn "9"

open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open Xunit
open FsUnit.Xunit
open FsNes.Libretro.FSharp

[<Fact>]
let ``send は 1P と 2P の 8 ボタンの名前を渡し、名前が空の行で終える`` () =
    let got = ResizeArray<uint32 * uint32 * uint32 * uint32 * string>()
    let mutable command = 0u

    let cb =
        RetroEnvironmentFn(fun cmd data ->
            command <- cmd

            let read i =
                NativePtr.get (NativePtr.ofNativeInt<RetroInputDescriptor> data) i

            let mutable i = 0

            while i < 64 && (read i).description <> 0n do
                let d = read i
                got.Add(d.port, d.device, d.index, d.id, string (Marshal.PtrToStringAnsi d.description))
                i <- i + 1

            1uy)

    InputDescriptors.send cb

    let want =
        [ for port in 0u .. 1u do
              for id, name in
                  [ 4u, "D-Pad Up"
                    5u, "D-Pad Down"
                    6u, "D-Pad Left"
                    7u, "D-Pad Right"
                    0u, "B"
                    8u, "A"
                    2u, "Select"
                    3u, "Start" ] do
                  port, 1u, 0u, id, name ]

    command |> should equal 11u
    Marshal.SizeOf<RetroInputDescriptor>() |> should equal 24
    List.ofSeq got |> should equal want
