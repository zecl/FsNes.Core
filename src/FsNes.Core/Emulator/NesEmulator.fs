namespace FsNes.Core.Emulator

open FsNes.Core
open FsNes.Core.Cartridge
open FsNes.Core.Mapper

type NesEmulator private (initial: NesMachine, nsf: NsfPlayer option) =

    let mutable machine = initial
#if !FABLE_COMPILER
    let watch = IdleWatch()
    let mutable idleSkip = true
    let mutable lastSteps = 0
#endif

    [<Literal>]
    static let StepCap = 3_000_000

#if !FABLE_COMPILER
    static member LoadRom(path: string) : Result<NesEmulator, INes.INesError> =
        NesMachine.loadRom path |> Result.map (fun m -> NesEmulator(m, None))
#endif

    static member LoadRomBytes(data: byte[]) : Result<NesEmulator, INes.INesError> =
        NesMachine.loadRomBytes data |> Result.map (fun m -> NesEmulator(m, None))

    static member LoadNsf(data: byte[]) : Result<NesEmulator, NsfError> =
        NsfPlayer.Load data |> Result.map (fun p -> NesEmulator(p.Machine, Some p))

    member _.Machine = machine

    member _.Nsf = nsf

#if !FABLE_COMPILER
    member _.IdleSkip
        with get () = idleSkip
        and set (on: bool) = idleSkip <- on

    member _.LastSteps = lastSteps
#endif

    interface IEmulator with
        member _.RunFrame() =
            match nsf with
            | Some p -> (p :> IEmulator).RunFrame()
            | None ->
                let target = NesMachine.frameCount machine + 1UL
                let mutable steps = 0
#if !FABLE_COMPILER
                let mutable nextCheck = if idleSkip then 0 else System.Int32.MaxValue
                NesMachine.resetWatch machine watch
#endif

                while NesMachine.frameCount machine < target && steps < StepCap do
#if FABLE_COMPILER
                    match NesMachine.stepInPlace machine with
                    | ValueNone -> ()
                    | ValueSome e -> failwithf "NesEmulator.RunFrame: step error at step %d: %A" steps e

                    steps <- steps + 1
#else
                    let limit = min StepCap (max nextCheck (steps + 1))

                    steps <-
                        if idleSkip then
                            NesMachine.runSteps machine target steps limit
                        else
                            NesMachine.runStepsUnwatched machine target steps limit

                    if idleSkip && (steps >= nextCheck || steps < limit) then
                        let after = NesMachine.idleCheckWatching machine watch target steps
                        nextCheck <- if steps >= nextCheck then after else min nextCheck after
#endif

#if !FABLE_COMPILER
                lastSteps <- steps
#endif

                if (NesMachine.ppu machine).FrameCount < target then
                    failwithf "NesEmulator.RunFrame: フレーム境界に到達せず StepCap(%d) を超過した" StepCap

        member _.FrameBuffer = (NesMachine.ppu machine).FrameBuffer

        member _.SetInput(player, buttons) =
            NesMachine.setInput machine player buttons

        member _.DrainAudio() =
            let m', samples = NesMachine.drainAudio machine
            machine <- m'
            samples

        member _.AudioSampleRate = 44_100

    interface ISaveState with
        member _.SaveState() =
            SaveState.serialize (SaveState.toDto machine)

        member _.LoadState(bytes: byte[]) =
            match SaveState.deserialize bytes |> Result.bind (SaveState.applyChecked machine) with
            | Ok m -> machine <- m
            | Error e -> failwith e


    member _.SaveStateDto() : SaveStateDto.SaveState = SaveState.toDto machine

    member _.SaveStateDtoReusing(prev: SaveStateDto.SaveState) : SaveStateDto.SaveState =
        SaveState.toDtoReusing (Some prev) machine

    member _.LoadStateDto(dto: SaveStateDto.SaveState) : unit =
        match SaveState.applyDto machine dto with
        | Ok m -> machine <- m
        | Error e -> failwith e

    member _.TryLoadStateDto(dto: SaveStateDto.SaveState) : Result<unit, string> =
        match SaveState.applyChecked machine dto with
        | Ok m ->
            machine <- m
            Ok()
        | Error e -> Error e

    member _.SetCheats(codes: FsNes.Core.Bus.CheatCode[]) : unit = (NesMachine.cheats machine).Set codes

    interface IBatterySave with
        member _.TrySaveBattery() : byte[] option = NesMachine.trySaveBattery machine
        member _.TryLoadBattery(bytes: byte[]) : bool = NesMachine.tryLoadBattery machine bytes

    interface ISoftReset with
        member _.SoftReset() =
            match nsf with
            | Some p -> p.SelectSong p.Song
            | None -> machine <- NesMachine.softReset machine

    interface IExpansionInput with
        member _.SetHyperShot(player: int, run: bool, jump: bool) =
            machine <- NesMachine.setHyperShot player run jump machine

        member _.SetOekaTablet(x: int, y: int, touch: bool, click: bool) =
            machine <- NesMachine.setOekaTablet x y touch click machine

        member _.SetZapper(x: int, y: int, trigger: bool) =
            machine <- NesMachine.setZapper x y trigger machine

        member _.ZapperAttached
            with get () = machine.Bus.Zapper.Attached
            and set (on: bool) = machine <- NesMachine.setZapperAttached on machine

        member _.SetPaddle(x: int, button: bool) =
            machine <- NesMachine.setPaddle x button machine

        member _.PaddleAttached
            with get () = machine.Bus.Paddle.Attached
            and set (kind: Input.PaddleKind option) = machine <- NesMachine.setPaddleAttached kind machine

        member _.SetMicrophone(held: bool) =
            machine <- NesMachine.setMicrophone held machine

        member _.SetFamilyKeys(pressed: int[]) =
            machine <- NesMachine.setFamilyKeys pressed machine

        member _.FamilyKeyboardAttached
            with get () = machine.Bus.FamilyKeyboard.Attached
            and set (on: bool) = machine <- NesMachine.setFamilyKeyboardAttached on machine

    interface IAudibleChannels with
        member _.AudibleMask
            with get () = (NesMachine.apu machine).AudibleMask
            and set (mask) = machine <- NesMachine.withAudibleMask mask machine

    interface IAudioStems with
        member _.StemsEnabled
            with get () = (NesMachine.apu machine).StemsOn
            and set (on) = machine <- NesMachine.withStems on machine

        member _.DrainAudioStems() =
            let m', samples, stems = NesMachine.drainAudioWithStems machine
            machine <- m'
            samples, stems

    interface ISystemPaletteOrder with
        member _.RedInLowByte
            with get () = (NesMachine.ppuBus machine).RedInLowByte
            and set (v) = (NesMachine.ppuBus machine).RedInLowByte <- v

    interface ISystemPalette with
        member _.SystemPalette
            with get () = (NesMachine.ppuBus machine).Palette
            and set (v) = (NesMachine.ppuBus machine).Palette <- v
