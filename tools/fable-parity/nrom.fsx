// 合成 ROM の形（PRG 16KB を $C000-$FFFF に置く NROM）。ベクタは NMI・RESET・IRQ とも $C000
#load "../common.fsx"

open System.IO
open Common

let write (program: byte list) =
    main (fun () ->
        match arguments [] [] with
        | _, [ path ] ->
            let header =
                Array.append [| 0x4euy; 0x45uy; 0x53uy; 0x1auy; 1uy |] (Array.zeroCreate 11)

            let prg = Array.zeroCreate<byte> 0x4000
            List.iteri (fun i b -> prg[i] <- b) program

            for vector in [ 0x3ffa; 0x3ffc; 0x3ffe ] do
                prg[vector + 1] <- 0xc0uy

            let rom = Array.append header prg
            File.WriteAllBytes(path, rom)
            printfn $"wrote {path} ({rom.Length} bytes)"
            0
        | _ -> failwith "書き出す .nes の道を 1 つ渡す")
