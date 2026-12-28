namespace FsNes.Core.Emulator

open FsNes.Core
open FsNes.Core.Cartridge
open FsNes.Core.Cpu
open FsNes.Core.Mapper

[<Sealed>]
type NsfPlayer private (header: NsfHeader, machine: NesMachine) =

    static let ReturnPc = 0x4100us

    static let CpuHz = 1_789_773.0

    static let FrameCycles = CpuHz / 60.0988

    static let CallBudgetCycles = CpuHz

    let playPeriod = float header.NtscSpeedMicros * CpuHz / 1_000_000.0

    let mutable song = header.StartingSong - 1
    let mutable nextPlayAt = 0.0
    let mutable playCalls = 0

    let cpu () = NesMachine.cpu machine

    let call (address: int) =
        let c = cpu ()
        let ret = int ReturnPc - 1
        let sp = int c.SP
        NesMachine.poke machine (uint16 (0x100 + sp)) (byte (ret >>> 8)) |> ignore

        NesMachine.poke machine (uint16 (0x100 + ((sp - 1) &&& 0xFF))) (byte ret)
        |> ignore

        c.SP <- byte (sp - 2)
        c.PC <- uint16 address
        let limit = c.Cycles + CallBudgetCycles
        let mutable running = true

        while running do
            let now = cpu ()

            if now.PC = ReturnPc || now.Cycles >= limit then
                running <- false
            else
                match NesMachine.stepInPlace machine with
                | ValueNone -> ()
                | ValueSome _ -> running <- false

    let reset (index: int) =
        let ram = NesMachine.ram machine
        Array.fill ram 0 ram.Length 0uy
        let prgRam = (NesMachine.cartridge machine).PrgRam
        Array.fill prgRam 0 prgRam.Length 0uy

        for a in 0x4000..0x4013 do
            NesMachine.write machine (uint16 a) 0uy

        NesMachine.write machine 0x4015us 0x0Fuy
        NesMachine.write machine 0x4017us 0x40uy

        NesMachine.write machine 0x2006us 0x3Fuy
        NesMachine.write machine 0x2006us 0x00uy
        NesMachine.write machine 0x2007us 0x0Fuy
        NesMachine.write machine 0x2006us 0x00uy
        NesMachine.write machine 0x2006us 0x00uy

        if Nsf.isBankswitched header then
            header.InitialBanks
            |> Array.iteri (fun i b -> NesMachine.write machine (0x5FF8us + uint16 i) b)

        let c = cpu ()
        c.A <- byte index
        c.X <- 0uy
        c.Y <- 0uy
        c.SP <- 0xFDuy
        c.P <- StatusFlags.U ||| StatusFlags.I
        call header.InitAddress
        song <- index
        playCalls <- 0
        nextPlayAt <- (cpu ()).Cycles

    static member Load(data: byte[]) : Result<NsfPlayer, NsfError> =
        match Nsf.parseHeader data with
        | Error e -> Error e
        | Ok h ->
            let cart = Nsf.toCartridge h data

            let mapper =
                MapperState.Nsf
                    { Banks = Nsf.banksAtReset h
                      Chips = MapperNsf.chipsFor h.ExpansionFlags }

            let player = NsfPlayer(h, NesMachine.fromCartridge cart mapper)
            player.SelectSong(h.StartingSong - 1)
            Ok player

    member _.Header = header

    member _.Machine = machine

    member _.Song = song

    member _.PlayCalls = playCalls

    member _.SelectSong(index: int) =
        reset (((index % header.SongCount) + header.SongCount) % header.SongCount)

    member _.RunCycles(cycles: float) =
        let start = (cpu ()).Cycles

        if abs (nextPlayAt - start) > playPeriod then
            nextPlayAt <- start

        let finish = start + cycles

        while (cpu ()).Cycles < finish do
            let now = (cpu ()).Cycles

            if now >= nextPlayAt then
                call header.PlayAddress
                playCalls <- playCalls + 1
                nextPlayAt <- nextPlayAt + playPeriod
            else
                NesMachine.idle machine (max 1 (int (ceil (min nextPlayAt finish - now))))

    interface IEmulator with
        member this.RunFrame() = this.RunCycles FrameCycles
        member _.FrameBuffer = (NesMachine.ppu machine).FrameBuffer
        member _.SetInput(_, _) = ()

        member _.DrainAudio() =
            let _, samples = NesMachine.drainAudio machine
            samples

        member _.AudioSampleRate = 44_100
