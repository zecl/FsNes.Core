module FsNes.Core.Tests.Unit.Emulator.AudibleChannelsTests

open Xunit
open FsUnit.Xunit
open FsNes.Core
open FsNes.Core.Apu
open FsNes.Core.Emulator

/// 合成 iNES ROM（NROM・PRG 16KB / CHR 8KB）
let private mkNrom () : byte[] =
    let header = Array.zeroCreate<byte> 16
    header.[0] <- 0x4Euy
    header.[1] <- 0x45uy
    header.[2] <- 0x53uy
    header.[3] <- 0x1Auy // "NES\x1A"
    header.[4] <- 1uy // PRG 16KB
    header.[5] <- 1uy // CHR 8KB

    Array.concat [ header; Array.zeroCreate 16384; Array.zeroCreate 8192 ]

let private loadEmu () : NesEmulator =
    match NesEmulator.LoadRomBytes(mkNrom ()) with
    | Ok e -> e
    | Error err -> failwithf "load failed: %A" err

[<Fact>]
let ``既定は全 ch 可聴（呼ばなければ出荷時と同じ）`` () =
    let e = loadEmu ()
    (e :> IAudibleChannels).AudibleMask |> should equal AudibleMask.allOn

[<Fact>]
let ``set した mask が get で返る`` () =
    let e = loadEmu ()
    let ac = e :> IAudibleChannels

    let muted =
        { AudibleMask.allOn with
            Triangle = false
            Dmc = false }

    ac.AudibleMask <- muted
    ac.AudibleMask |> should equal muted

[<Fact>]
let ``set した mask が APU の状態まで届く`` () =
    let e = loadEmu ()

    let muted = { AudibleMask.allOn with Noise = false }

    (e :> IAudibleChannels).AudibleMask <- muted

    (NesMachine.apu e.Machine).AudibleMask |> should equal muted

[<Fact>]
let ``IEmulator しか持たない呼び出し側からキャストで到達できる`` () =
    let e = loadEmu () :> IEmulator

    match box e with
    | :? IAudibleChannels as ac ->
        ac.AudibleMask <-
            { AudibleMask.allOn with
                Pulse1 = false }

        ac.AudibleMask.Pulse1 |> should equal false
    | _ -> failwith "IEmulator から IAudibleChannels へ到達できない（フロントが配線できない）"

[<Fact>]
let ``mask は RunFrame を跨いで維持される`` () =
    let e = loadEmu ()
    let ac = e :> IAudibleChannels

    let muted =
        { AudibleMask.allOn with
            Pulse2 = false
            Dmc = false }

    ac.AudibleMask <- muted

    for _ in 1..3 do
        (e :> IEmulator).RunFrame()

    ac.AudibleMask |> should equal muted

[<Fact>]
let ``AudibleMask を触らなければ allOn のままで、maskedMix は Mixer.mix と一致する`` () =
    let e = loadEmu ()

    for _ in 1..3 do
        (e :> IEmulator).RunFrame()

    (e :> IAudibleChannels).AudibleMask |> should equal AudibleMask.allOn

    let mask = (NesMachine.apu e.Machine).AudibleMask

    AudibleMask.maskedMix mask 8 4 10 6 50
    |> should (equalWithin 1e-9) (Mixer.mix 8 4 10 6 50)
