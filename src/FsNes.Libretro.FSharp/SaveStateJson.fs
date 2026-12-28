namespace FsNes.Libretro.FSharp

open System.Buffers
open System.Text.Json
open System.Threading
open FsNes.Core.Emulator
open FsNes.Core.Input
open FsNes.Core.Mapper

// ordered なら前から順に取る。1 つでも名前が違えば、あとは読まずに Matched が false になる。
// ordered でなければ名前で探す。同じ名前が 2 つあれば全部を読んで最後の値を採り、無い欄は型の既定値（参照型は null）にする。
// どちらも STJ が F# のレコードを読むときと同じ結果になる。
type private Fields(element: JsonElement, ordered: bool) =
    let mutable rest = element.EnumerateObject()
    let mutable matched = true

    // 普通のセーブは書いた順に並んでいるので、まず順に取る。欄の抜け・余り・入れ替わり・重複があれば、名前で読み直す。
    static member Parse(element: JsonElement, read: Fields -> 'T) : 'T =
        let inOrder = Fields(element, true)
        let value = read inOrder

        if inOrder.Matched then
            value
        else
            read (Fields(element, false))

    member _.Matched: bool = matched && not (rest.MoveNext())

    member private _.Read(name: string, read: JsonElement -> 'T) : 'T =
        let mutable value = Unchecked.defaultof<'T>

        if ordered then
            matched <- matched && rest.MoveNext() && rest.Current.NameEquals name

            if matched then
                value <- read rest.Current.Value
        else
            for property in element.EnumerateObject() do
                if property.NameEquals name then
                    value <- read property.Value

        value

    member private this.OrNull(name: string, read: JsonElement -> 'T) : 'T =
        this.Read(
            name,
            fun e ->
                if e.ValueKind = JsonValueKind.Null then
                    Unchecked.defaultof<'T>
                else
                    read e
        )

    member private this.Array(name: string, read: JsonElement -> 'T) : 'T[] =
        this.OrNull(
            name,
            fun e ->
                let items = Array.zeroCreate<'T> (e.GetArrayLength())
                let mutable i = 0

                for item in e.EnumerateArray() do
                    items.[i] <- read item
                    i <- i + 1

                items
        )

    member this.Bool(name: string) : bool = this.Read(name, _.GetBoolean())
    member this.Byte(name: string) : byte = this.Read(name, _.GetByte())
    member this.UInt16(name: string) : uint16 = this.Read(name, _.GetUInt16())
    member this.Int(name: string) : int = this.Read(name, _.GetInt32())
    member this.UInt32(name: string) : uint32 = this.Read(name, _.GetUInt32())
    member this.Int64(name: string) : int64 = this.Read(name, _.GetInt64())
    member this.UInt64(name: string) : uint64 = this.Read(name, _.GetUInt64())

    member this.String(name: string) : string =
        this.OrNull(name, (fun e -> nonNull (e.GetString())))

    member this.Bytes(name: string) : byte[] =
        this.OrNull(name, _.GetBytesFromBase64())

    member this.Ints(name: string) : int[] = this.Array(name, _.GetInt32())
    member this.Bools(name: string) : bool[] = this.Array(name, _.GetBoolean())

    member this.Record(name: string, read: Fields -> 'T) : 'T =
        this.OrNull(name, (fun e -> Fields.Parse(e, read)))

    member this.Records(name: string, read: Fields -> 'T) : 'T[] =
        this.Array(
            name,
            fun e ->
                if e.ValueKind = JsonValueKind.Null then
                    Unchecked.defaultof<'T>
                else
                    Fields.Parse(e, read)
        )

// F# は source generator を走らせられず、reflection の直列化は NativeAOT で動かないので、欄を 1 つずつ書く。
// Core の reflection 直列化とバイト一致することと、欄の抜けは FsNes.Libretro.FSharp.Tests で見ている。
module SaveStateJson =
    let private recordValue (w: Utf8JsonWriter) (write: Utf8JsonWriter -> 'T -> unit) (v: 'T) =
        if isNull (box v) then
            w.WriteNullValue()
        else
            w.WriteStartObject()
            write w v
            w.WriteEndObject()

    let private array (w: Utf8JsonWriter) (name: string) (write: 'T -> unit) (v: 'T[]) =
        if isNull (box v) then
            w.WriteNull name
        else
            w.WriteStartArray name

            for item in v do
                write item

            w.WriteEndArray()

    let private record (w: Utf8JsonWriter) (name: string) (write: Utf8JsonWriter -> 'T -> unit) (v: 'T) =
        w.WritePropertyName name
        recordValue w write v

    let private records (w: Utf8JsonWriter) (name: string) (write: Utf8JsonWriter -> 'T -> unit) (v: 'T[]) =
        array w name (recordValue w write) v

    let private bytes (w: Utf8JsonWriter) (name: string) (v: byte[]) =
        if isNull (box v) then
            w.WriteNull name
        else
            w.WriteBase64String(name, System.ReadOnlySpan<byte> v)

    let private ints (w: Utf8JsonWriter) (name: string) (v: int[]) =
        array w name (fun (n: int) -> w.WriteNumberValue n) v

    let private bools (w: Utf8JsonWriter) (name: string) (v: bool[]) =
        array w name (fun (b: bool) -> w.WriteBooleanValue b) v

    let private writeVrcIrq (w: Utf8JsonWriter) (v: VrcIrqFull) =
        w.WriteNumber("Latch", int v.Latch)
        w.WriteNumber("Counter", int v.Counter)
        w.WriteNumber("Prescaler", v.Prescaler)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("CycleMode", v.CycleMode)
        w.WriteBoolean("AckEnable", v.AckEnable)
        w.WriteBoolean("Pending", v.Pending)

    let private readVrcIrq (o: Fields) : VrcIrqFull =
        { Latch = o.Byte "Latch"
          Counter = o.Byte "Counter"
          Prescaler = o.Int "Prescaler"
          Enabled = o.Bool "Enabled"
          CycleMode = o.Bool "CycleMode"
          AckEnable = o.Bool "AckEnable"
          Pending = o.Bool "Pending" }

    let private writeVrc6Audio (w: Utf8JsonWriter) (v: Vrc6AudioFull) =
        w.WriteBoolean("P1Enabled", v.P1Enabled)
        w.WriteBoolean("P1Mode", v.P1Mode)
        w.WriteNumber("P1Duty", v.P1Duty)
        w.WriteNumber("P1Volume", v.P1Volume)
        w.WriteNumber("P1Period", v.P1Period)
        w.WriteNumber("P1Timer", v.P1Timer)
        w.WriteNumber("P1Step", v.P1Step)
        w.WriteBoolean("P2Enabled", v.P2Enabled)
        w.WriteBoolean("P2Mode", v.P2Mode)
        w.WriteNumber("P2Duty", v.P2Duty)
        w.WriteNumber("P2Volume", v.P2Volume)
        w.WriteNumber("P2Period", v.P2Period)
        w.WriteNumber("P2Timer", v.P2Timer)
        w.WriteNumber("P2Step", v.P2Step)
        w.WriteBoolean("SawEnabled", v.SawEnabled)
        w.WriteNumber("SawRate", v.SawRate)
        w.WriteNumber("SawPeriod", v.SawPeriod)
        w.WriteNumber("SawTimer", v.SawTimer)
        w.WriteNumber("SawAccum", v.SawAccum)
        w.WriteNumber("SawStep", v.SawStep)
        w.WriteBoolean("SawHalf", v.SawHalf)
        w.WriteBoolean("Halt", v.Halt)
        w.WriteNumber("FreqShift", v.FreqShift)

    let private readVrc6Audio (o: Fields) : Vrc6AudioFull =
        { P1Enabled = o.Bool "P1Enabled"
          P1Mode = o.Bool "P1Mode"
          P1Duty = o.Int "P1Duty"
          P1Volume = o.Int "P1Volume"
          P1Period = o.Int "P1Period"
          P1Timer = o.Int "P1Timer"
          P1Step = o.Int "P1Step"
          P2Enabled = o.Bool "P2Enabled"
          P2Mode = o.Bool "P2Mode"
          P2Duty = o.Int "P2Duty"
          P2Volume = o.Int "P2Volume"
          P2Period = o.Int "P2Period"
          P2Timer = o.Int "P2Timer"
          P2Step = o.Int "P2Step"
          SawEnabled = o.Bool "SawEnabled"
          SawRate = o.Int "SawRate"
          SawPeriod = o.Int "SawPeriod"
          SawTimer = o.Int "SawTimer"
          SawAccum = o.Int "SawAccum"
          SawStep = o.Int "SawStep"
          SawHalf = o.Bool "SawHalf"
          Halt = o.Bool "Halt"
          FreqShift = o.Int "FreqShift" }

    let private writeVrc3Irq (w: Utf8JsonWriter) (v: Vrc3IrqFull) =
        w.WriteNumber("Latch", v.Latch)
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("Mode8", v.Mode8)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("AckEnable", v.AckEnable)
        w.WriteBoolean("Pending", v.Pending)

    let private readVrc3Irq (o: Fields) : Vrc3IrqFull =
        { Latch = o.Int "Latch"
          Counter = o.Int "Counter"
          Mode8 = o.Bool "Mode8"
          Enabled = o.Bool "Enabled"
          AckEnable = o.Bool "AckEnable"
          Pending = o.Bool "Pending" }

    let private writeBandaiFcgIrq (w: Utf8JsonWriter) (v: BandaiFcgIrqFull) =
        w.WriteNumber("Reload", v.Reload)
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readBandaiFcgIrq (o: Fields) : BandaiFcgIrqFull =
        { Reload = o.Int "Reload"
          Counter = o.Int "Counter"
          Enabled = o.Bool "Enabled"
          Pending = o.Bool "Pending" }

    let private writeSerialEeprom (w: Utf8JsonWriter) (v: SerialEepromFull) =
        bytes w "Memory" v.Memory
        w.WriteNumber("Phase", v.Phase)
        w.WriteNumber("PhaseAfterAck", v.PhaseAfterAck)
        w.WriteNumber("Shift", v.Shift)
        w.WriteNumber("BitCount", v.BitCount)
        w.WriteNumber("Address", v.Address)
        w.WriteNumber("WritePointer", v.WritePointer)
        ints w "PendingAddresses" v.PendingAddresses
        bytes w "PendingValues" v.PendingValues
        w.WriteBoolean("MasterAcked", v.MasterAcked)
        w.WriteBoolean("DriveLow", v.DriveLow)
        w.WriteNumber("PrevScl", v.PrevScl)
        w.WriteNumber("PrevSda", v.PrevSda)

    let private readSerialEeprom (o: Fields) : SerialEepromFull =
        { Memory = o.Bytes "Memory"
          Phase = o.Int "Phase"
          PhaseAfterAck = o.Int "PhaseAfterAck"
          Shift = o.Int "Shift"
          BitCount = o.Int "BitCount"
          Address = o.Int "Address"
          WritePointer = o.Int "WritePointer"
          PendingAddresses = o.Ints "PendingAddresses"
          PendingValues = o.Bytes "PendingValues"
          MasterAcked = o.Bool "MasterAcked"
          DriveLow = o.Bool "DriveLow"
          PrevScl = o.Int "PrevScl"
          PrevSda = o.Int "PrevSda" }

    let private writeNamco163Irq (w: Utf8JsonWriter) (v: Namco163IrqFull) =
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readNamco163Irq (o: Fields) : Namco163IrqFull =
        { Counter = o.Int "Counter"
          Enabled = o.Bool "Enabled"
          Pending = o.Bool "Pending" }

    let private writeNamco163Audio (w: Utf8JsonWriter) (v: Namco163AudioFull) =
        bytes w "SoundRam" v.SoundRam
        w.WriteNumber("SoundAddr", int v.SoundAddr)
        w.WriteBoolean("AutoInc", v.AutoInc)
        w.WriteNumber("UpdateChannel", v.UpdateChannel)
        w.WriteNumber("UpdateTimer", v.UpdateTimer)
        ints w "ChannelOut" v.ChannelOut
        w.WriteBoolean("SoundDisable", v.SoundDisable)

    let private readNamco163Audio (o: Fields) : Namco163AudioFull =
        { SoundRam = o.Bytes "SoundRam"
          SoundAddr = o.Byte "SoundAddr"
          AutoInc = o.Bool "AutoInc"
          UpdateChannel = o.Int "UpdateChannel"
          UpdateTimer = o.Int "UpdateTimer"
          ChannelOut = o.Ints "ChannelOut"
          SoundDisable = o.Bool "SoundDisable" }

    let private writeMmc5Irq (w: Utf8JsonWriter) (v: Mmc5IrqFull) =
        w.WriteNumber("Compare", v.Compare)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readMmc5Irq (o: Fields) : Mmc5IrqFull =
        { Compare = o.Int "Compare"
          Enabled = o.Bool "Enabled"
          Pending = o.Bool "Pending" }

    let private writeVrc7Audio (w: Utf8JsonWriter) (v: Vrc7AudioFull) =
        bytes w "Custom" v.Custom
        ints w "ChFnum" v.ChFnum
        ints w "ChBlock" v.ChBlock
        ints w "ChInst" v.ChInst
        ints w "ChVol" v.ChVol
        bools w "ChKeyOn" v.ChKeyOn
        bools w "ChSustain" v.ChSustain
        ints w "OpPhase" v.OpPhase
        ints w "OpEnv" v.OpEnv
        ints w "OpEgState" v.OpEgState
        ints w "ModFb0" v.ModFb0
        ints w "ModFb1" v.ModFb1
        w.WriteNumber("Addr", v.Addr)
        w.WriteNumber("Divider", v.Divider)
        w.WriteNumber("Level", v.Level)
        w.WriteBoolean("Silence", v.Silence)

    let private readVrc7Audio (o: Fields) : Vrc7AudioFull =
        { Custom = o.Bytes "Custom"
          ChFnum = o.Ints "ChFnum"
          ChBlock = o.Ints "ChBlock"
          ChInst = o.Ints "ChInst"
          ChVol = o.Ints "ChVol"
          ChKeyOn = o.Bools "ChKeyOn"
          ChSustain = o.Bools "ChSustain"
          OpPhase = o.Ints "OpPhase"
          OpEnv = o.Ints "OpEnv"
          OpEgState = o.Ints "OpEgState"
          ModFb0 = o.Ints "ModFb0"
          ModFb1 = o.Ints "ModFb1"
          Addr = o.Int "Addr"
          Divider = o.Int "Divider"
          Level = o.Int "Level"
          Silence = o.Bool "Silence" }

    let private writeJalecoSs88006Irq (w: Utf8JsonWriter) (v: JalecoSs88006IrqFull) =
        w.WriteNumber("Reload", v.Reload)
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteNumber("CounterMask", v.CounterMask)
        w.WriteBoolean("Pending", v.Pending)

    let private readJalecoSs88006Irq (o: Fields) : JalecoSs88006IrqFull =
        { Reload = o.Int "Reload"
          Counter = o.Int "Counter"
          Enabled = o.Bool "Enabled"
          CounterMask = o.Int "CounterMask"
          Pending = o.Bool "Pending" }

    let private writeFme7Irq (w: Utf8JsonWriter) (v: Fme7IrqFull) =
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("CounterEnabled", v.CounterEnabled)
        w.WriteBoolean("IrqEnabled", v.IrqEnabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readFme7Irq (o: Fields) : Fme7IrqFull =
        { Counter = o.Int "Counter"
          CounterEnabled = o.Bool "CounterEnabled"
          IrqEnabled = o.Bool "IrqEnabled"
          Pending = o.Bool "Pending" }

    let private writeSunsoft5BTone (w: Utf8JsonWriter) (v: Sunsoft5BTone) =
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("High", v.High)

    let private readSunsoft5BTone (o: Fields) : Sunsoft5BTone =
        { Counter = o.Int "Counter"
          High = o.Bool "High" }

    let private writeFme75BAudio (w: Utf8JsonWriter) (v: Fme75BAudioFull) =
        bytes w "Registers" v.Registers
        w.WriteNumber("Select", v.Select)
        w.WriteBoolean("WritesEnabled", v.WritesEnabled)
        w.WriteNumber("Prescaler", v.Prescaler)
        records w "Tones" writeSunsoft5BTone v.Tones

    let private readFme75BAudio (o: Fields) : Fme75BAudioFull =
        { Registers = o.Bytes "Registers"
          Select = o.Int "Select"
          WritesEnabled = o.Bool "WritesEnabled"
          Prescaler = o.Int "Prescaler"
          Tones = o.Records("Tones", readSunsoft5BTone) }

    let private writeIremH3001Irq (w: Utf8JsonWriter) (v: IremH3001IrqFull) =
        w.WriteNumber("Counter", v.Counter)
        w.WriteNumber("Reload", v.Reload)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readIremH3001Irq (o: Fields) : IremH3001IrqFull =
        { Counter = o.Int "Counter"
          Reload = o.Int "Reload"
          Enabled = o.Bool "Enabled"
          Pending = o.Bool "Pending" }

    let private writeSunsoft3Irq (w: Utf8JsonWriter) (v: Sunsoft3IrqFull) =
        w.WriteNumber("Counter", v.Counter)
        w.WriteBoolean("Latch", v.Latch)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("Pending", v.Pending)

    let private readSunsoft3Irq (o: Fields) : Sunsoft3IrqFull =
        { Counter = o.Int "Counter"
          Latch = o.Bool "Latch"
          Enabled = o.Bool "Enabled"
          Pending = o.Bool "Pending" }

    let private writeMmc3Irq (w: Utf8JsonWriter) (v: Mmc3IrqFull) =
        w.WriteNumber("Latch", int v.Latch)
        w.WriteNumber("Counter", int v.Counter)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("ReloadPending", v.ReloadPending)
        w.WriteBoolean("LastA12", v.LastA12)
        w.WriteBoolean("Pending", v.Pending)
        w.WriteNumber("LowCycles", v.LowCycles)
        w.WriteBoolean("PendingFromSchedule", v.PendingFromSchedule)
        w.WriteNumber("DelayRemaining", v.DelayRemaining)

    let private readMmc3Irq (o: Fields) : Mmc3IrqFull =
        { Latch = o.Byte "Latch"
          Counter = o.Byte "Counter"
          Enabled = o.Bool "Enabled"
          ReloadPending = o.Bool "ReloadPending"
          LastA12 = o.Bool "LastA12"
          Pending = o.Bool "Pending"
          LowCycles = o.Int "LowCycles"
          PendingFromSchedule = o.Bool "PendingFromSchedule"
          DelayRemaining = o.Int "DelayRemaining" }

    let private writeControllerState (w: Utf8JsonWriter) (v: ControllerState) =
        w.WriteNumber("Buttons", int v.Buttons)
        w.WriteBoolean("Strobe", v.Strobe)
        w.WriteNumber("ShiftIndex", v.ShiftIndex)

    let private readControllerState (o: Fields) : ControllerState =
        { Buttons = o.Byte "Buttons"
          Strobe = o.Bool "Strobe"
          ShiftIndex = o.Int "ShiftIndex" }

    let private writeSync (w: Utf8JsonWriter) (v: SaveStateDto.SyncDto) =
        w.WriteBoolean("WantNmi", v.WantNmi)
        w.WriteBoolean("LastNmi", v.LastNmi)
        w.WriteBoolean("WantIrq", v.WantIrq)
        w.WriteBoolean("LastIrq", v.LastIrq)
        w.WriteNumber("BusAccessCount", v.BusAccessCount)

    let private readSync (o: Fields) : SaveStateDto.SyncDto =
        { WantNmi = o.Bool "WantNmi"
          LastNmi = o.Bool "LastNmi"
          WantIrq = o.Bool "WantIrq"
          LastIrq = o.Bool "LastIrq"
          BusAccessCount = o.Int "BusAccessCount" }

    let private writeCpu (w: Utf8JsonWriter) (v: SaveStateDto.CpuDto) =
        w.WriteNumber("A", int v.A)
        w.WriteNumber("X", int v.X)
        w.WriteNumber("Y", int v.Y)
        w.WriteNumber("SP", int v.SP)
        w.WriteNumber("PC", int v.PC)
        w.WriteNumber("P", int v.P)
        w.WriteNumber("Cycles", v.Cycles)
        w.WriteBoolean("NmiPending", v.NmiPending)
        w.WriteBoolean("IrqPending", v.IrqPending)
        w.WriteNumber("IrqDelay", v.IrqDelay)
        w.WriteBoolean("IrqBypassMask", v.IrqBypassMask)

    let private readCpu (o: Fields) : SaveStateDto.CpuDto =
        { A = o.Byte "A"
          X = o.Byte "X"
          Y = o.Byte "Y"
          SP = o.Byte "SP"
          PC = o.UInt16 "PC"
          P = o.Byte "P"
          Cycles = o.UInt64 "Cycles"
          NmiPending = o.Bool "NmiPending"
          IrqPending = o.Bool "IrqPending"
          IrqDelay = o.Int "IrqDelay"
          IrqBypassMask = o.Bool "IrqBypassMask" }

    let private writeMmc2Latch (w: Utf8JsonWriter) (v: SaveStateDto.Mmc2LatchDto) =
        w.WriteNumber("Latch0Int", v.Latch0Int)
        w.WriteNumber("Latch1Int", v.Latch1Int)
        w.WriteNumber("Bank0FD", v.Bank0FD)
        w.WriteNumber("Bank0FE", v.Bank0FE)
        w.WriteNumber("Bank1FD", v.Bank1FD)
        w.WriteNumber("Bank1FE", v.Bank1FE)

    let private readMmc2Latch (o: Fields) : SaveStateDto.Mmc2LatchDto =
        { Latch0Int = o.Int "Latch0Int"
          Latch1Int = o.Int "Latch1Int"
          Bank0FD = o.Int "Bank0FD"
          Bank0FE = o.Int "Bank0FE"
          Bank1FD = o.Int "Bank1FD"
          Bank1FE = o.Int "Bank1FE" }

    let private writeMapper (w: Utf8JsonWriter) (v: SaveStateDto.MapperDto) =
        w.WriteNumber("Kind", v.Kind)
        w.WriteNumber("UxromPrgBank", v.UxromPrgBank)
        w.WriteNumber("AxromBank", v.AxromBank)
        w.WriteNumber("Mmc1ShiftReg", int v.Mmc1ShiftReg)
        w.WriteNumber("Mmc1ShiftCount", v.Mmc1ShiftCount)
        w.WriteNumber("Mmc1Control", int v.Mmc1Control)
        w.WriteNumber("Mmc1ChrBank0", int v.Mmc1ChrBank0)
        w.WriteNumber("Mmc1ChrBank1", int v.Mmc1ChrBank1)
        w.WriteNumber("Mmc1PrgBank", int v.Mmc1PrgBank)
        w.WriteNumber("Mmc3BankSelect", int v.Mmc3BankSelect)
        bytes w "Mmc3Banks" v.Mmc3Banks
        w.WriteNumber("Mmc3MirrorInt", v.Mmc3MirrorInt)
        w.WriteNumber("Mmc3PrgRamProtect", int v.Mmc3PrgRamProtect)
        w.WriteNumber("CnromChrBank", v.CnromChrBank)
        w.WriteBoolean("CnromProtectChrEnabled", v.CnromProtectChrEnabled)
        w.WriteNumber("CnromProtectLockedReads", v.CnromProtectLockedReads)
        w.WriteBoolean("Action52SameBank", v.Action52SameBank)
        w.WriteBoolean("Bandai74161ScreenB", v.Bandai74161ScreenB)
        w.WriteNumber("Bandai74161Variant", v.Bandai74161Variant)
        w.WriteBoolean("Sunsoft2ChrEnabled", v.Sunsoft2ChrEnabled)
        w.WriteNumber("GxromPrgBank", v.GxromPrgBank)
        w.WriteNumber("GxromChrBank", v.GxromChrBank)
        w.WriteNumber("Nina001Prg", v.Nina001Prg)
        w.WriteNumber("Nina001Chr0", v.Nina001Chr0)
        w.WriteNumber("Nina001Chr1", v.Nina001Chr1)
        w.WriteNumber("ColordreamsPrgBank", v.ColordreamsPrgBank)
        w.WriteNumber("ColordreamsChrBank", v.ColordreamsChrBank)
        w.WriteNumber("CamericaPrgBank", v.CamericaPrgBank)
        w.WriteNumber("Bf9096Block", v.Bf9096Block)
        w.WriteNumber("Bf9096Page", v.Bf9096Page)
        w.WriteNumber("Mmc2PrgBank", v.Mmc2PrgBank)
        w.WriteNumber("Mmc2MirrorInt", v.Mmc2MirrorInt)
        w.WriteNumber("Mmc4PrgBank", v.Mmc4PrgBank)
        w.WriteNumber("Mmc4MirrorInt", v.Mmc4MirrorInt)
        record w "ChrLatch" writeMmc2Latch v.ChrLatch
        w.WriteNumber("VrcMapper", v.VrcMapper)
        w.WriteNumber("VrcPrgLow", v.VrcPrgLow)
        w.WriteNumber("VrcPrgHigh", v.VrcPrgHigh)
        ints w "VrcChr" v.VrcChr
        w.WriteNumber("VrcMirrorInt", v.VrcMirrorInt)
        w.WriteBoolean("VrcPrgSwap", v.VrcPrgSwap)
        w.WriteBoolean("VrcWramEnable", v.VrcWramEnable)
        w.WriteNumber("Vrc6Mapper", v.Vrc6Mapper)
        w.WriteNumber("Vrc6Prg16", v.Vrc6Prg16)
        w.WriteNumber("Vrc6Prg8", v.Vrc6Prg8)
        ints w "Vrc6Chr" v.Vrc6Chr
        w.WriteNumber("Vrc6MirrorInt", v.Vrc6MirrorInt)
        w.WriteBoolean("Vrc6PrgRamEnable", v.Vrc6PrgRamEnable)
        record w "VrcIrq" writeVrcIrq v.VrcIrq
        record w "Vrc6Audio" writeVrc6Audio v.Vrc6Audio
        w.WriteNumber("Vrc1Prg8000", v.Vrc1Prg8000)
        w.WriteNumber("Vrc1PrgA000", v.Vrc1PrgA000)
        w.WriteNumber("Vrc1PrgC000", v.Vrc1PrgC000)
        w.WriteNumber("Vrc1Chr0", v.Vrc1Chr0)
        w.WriteNumber("Vrc1Chr1", v.Vrc1Chr1)
        w.WriteNumber("Vrc1MirrorInt", v.Vrc1MirrorInt)
        w.WriteNumber("Vrc3Prg16", v.Vrc3Prg16)
        record w "Vrc3Irq" writeVrc3Irq v.Vrc3Irq
        w.WriteNumber("BandaiPrg16", v.BandaiPrg16)
        ints w "BandaiChr" v.BandaiChr
        w.WriteNumber("BandaiMirrorInt", v.BandaiMirrorInt)
        record w "BandaiIrq" writeBandaiFcgIrq v.BandaiIrq
        record w "BandaiEeprom" writeSerialEeprom v.BandaiEeprom
        w.WriteNumber("BandaiVariant", v.BandaiVariant)
        w.WriteBoolean("BandaiPrgRam", v.BandaiPrgRam)
        w.WriteNumber("Namcot76BankSelect", int v.Namcot76BankSelect)
        bytes w "Namcot76Banks" v.Namcot76Banks
        w.WriteNumber("Namcot108BankSelect", int v.Namcot108BankSelect)
        bytes w "Namcot108Banks" v.Namcot108Banks
        bytes w "Namco163Chr" v.Namco163Chr
        bytes w "Namco163Nt" v.Namco163Nt
        bytes w "Namco163Prg" v.Namco163Prg
        record w "Namco163Irq" writeNamco163Irq v.Namco163Irq
        record w "Namco163Audio" writeNamco163Audio v.Namco163Audio
        w.WriteNumber("Mmc5PrgMode", v.Mmc5PrgMode)
        w.WriteNumber("Mmc5ChrMode", v.Mmc5ChrMode)
        w.WriteNumber("Mmc5ExRamMode", v.Mmc5ExRamMode)
        w.WriteNumber("Mmc5PrgRamBank", v.Mmc5PrgRamBank)
        bytes w "Mmc5PrgBanks" v.Mmc5PrgBanks
        ints w "Mmc5ChrBanks" v.Mmc5ChrBanks
        w.WriteNumber("Mmc5ChrUpper", v.Mmc5ChrUpper)
        w.WriteNumber("Mmc5NtMapping", int v.Mmc5NtMapping)
        w.WriteNumber("Mmc5FillTile", int v.Mmc5FillTile)
        w.WriteNumber("Mmc5FillAttr", int v.Mmc5FillAttr)
        w.WriteNumber("Mmc5RamProtect1", int v.Mmc5RamProtect1)
        w.WriteNumber("Mmc5RamProtect2", int v.Mmc5RamProtect2)
        bytes w "Mmc5ExRam" v.Mmc5ExRam
        w.WriteNumber("Mmc5MultA", int v.Mmc5MultA)
        w.WriteNumber("Mmc5MultB", int v.Mmc5MultB)
        record w "Mmc5Irq" writeMmc5Irq v.Mmc5Irq
        w.WriteNumber("Vrc7Prg0", v.Vrc7Prg0)
        w.WriteNumber("Vrc7Prg1", v.Vrc7Prg1)
        w.WriteNumber("Vrc7Prg2", v.Vrc7Prg2)
        ints w "Vrc7Chr" v.Vrc7Chr
        w.WriteNumber("Vrc7MirrorInt", v.Vrc7MirrorInt)
        w.WriteBoolean("Vrc7PrgRamEnable", v.Vrc7PrgRamEnable)
        record w "Vrc7Audio" writeVrc7Audio v.Vrc7Audio
        ints w "JalecoPrg" v.JalecoPrg
        ints w "JalecoChr" v.JalecoChr
        w.WriteNumber("JalecoMirrorInt", v.JalecoMirrorInt)
        record w "JalecoIrq" writeJalecoSs88006Irq v.JalecoIrq
        w.WriteNumber("SunsoftCommand", v.SunsoftCommand)
        bytes w "SunsoftChr" v.SunsoftChr
        bytes w "SunsoftPrg" v.SunsoftPrg
        w.WriteNumber("SunsoftWorkRam", int v.SunsoftWorkRam)
        w.WriteNumber("SunsoftMirror", v.SunsoftMirror)
        record w "SunsoftIrq" writeFme7Irq v.SunsoftIrq
        record w "SunsoftAudio" writeFme75BAudio v.SunsoftAudio
        bytes w "TaitoPrg" v.TaitoPrg
        bytes w "TaitoChr2K" v.TaitoChr2K
        bytes w "TaitoChr1K" v.TaitoChr1K
        w.WriteNumber("TaitoMirrorInt", v.TaitoMirrorInt)
        w.WriteNumber("TaitoRamPermission", int v.TaitoRamPermission)
        w.WriteNumber("TaitoX1017ChrMode", v.TaitoX1017ChrMode)
        bytes w "TaitoX1017RamPerm" v.TaitoX1017RamPerm
        bytes w "IremPrg" v.IremPrg
        bytes w "IremChr" v.IremChr
        w.WriteNumber("IremMirrorInt", v.IremMirrorInt)
        w.WriteNumber("IremG101Mode", v.IremG101Mode)
        record w "IremIrq" writeIremH3001Irq v.IremIrq
        bytes w "Sunsoft4Chr" v.Sunsoft4Chr
        bytes w "Sunsoft4Nt" v.Sunsoft4Nt
        w.WriteNumber("Sunsoft4PrgBank", int v.Sunsoft4PrgBank)
        w.WriteNumber("Sunsoft4Mirror", int v.Sunsoft4Mirror)
        w.WriteBoolean("Sunsoft4UseChrNt", v.Sunsoft4UseChrNt)
        w.WriteBoolean("Sunsoft4PrgRam", v.Sunsoft4PrgRam)
        bytes w "Sunsoft3Chr" v.Sunsoft3Chr
        w.WriteNumber("Sunsoft3PrgBank", int v.Sunsoft3PrgBank)
        w.WriteNumber("Sunsoft3Mirror", int v.Sunsoft3Mirror)
        record w "Sunsoft3Irq" writeSunsoft3Irq v.Sunsoft3Irq
        w.WriteNumber("JalecoJf17Chr", v.JalecoJf17Chr)
        w.WriteBoolean("JalecoJf17PrgFlag", v.JalecoJf17PrgFlag)
        w.WriteBoolean("JalecoJf17ChrFlag", v.JalecoJf17ChrFlag)
        w.WriteNumber("JalecoJf16Chr", v.JalecoJf16Chr)

    let private readMapper (o: Fields) : SaveStateDto.MapperDto =
        { Kind = o.Int "Kind"
          UxromPrgBank = o.Int "UxromPrgBank"
          AxromBank = o.Int "AxromBank"
          Mmc1ShiftReg = o.Byte "Mmc1ShiftReg"
          Mmc1ShiftCount = o.Int "Mmc1ShiftCount"
          Mmc1Control = o.Byte "Mmc1Control"
          Mmc1ChrBank0 = o.Byte "Mmc1ChrBank0"
          Mmc1ChrBank1 = o.Byte "Mmc1ChrBank1"
          Mmc1PrgBank = o.Byte "Mmc1PrgBank"
          Mmc3BankSelect = o.Byte "Mmc3BankSelect"
          Mmc3Banks = o.Bytes "Mmc3Banks"
          Mmc3MirrorInt = o.Int "Mmc3MirrorInt"
          Mmc3PrgRamProtect = o.Byte "Mmc3PrgRamProtect"
          CnromChrBank = o.Int "CnromChrBank"
          CnromProtectChrEnabled = o.Bool "CnromProtectChrEnabled"
          CnromProtectLockedReads = o.Int "CnromProtectLockedReads"
          Action52SameBank = o.Bool "Action52SameBank"
          Bandai74161ScreenB = o.Bool "Bandai74161ScreenB"
          Bandai74161Variant = o.Int "Bandai74161Variant"
          Sunsoft2ChrEnabled = o.Bool "Sunsoft2ChrEnabled"
          GxromPrgBank = o.Int "GxromPrgBank"
          GxromChrBank = o.Int "GxromChrBank"
          Nina001Prg = o.Int "Nina001Prg"
          Nina001Chr0 = o.Int "Nina001Chr0"
          Nina001Chr1 = o.Int "Nina001Chr1"
          ColordreamsPrgBank = o.Int "ColordreamsPrgBank"
          ColordreamsChrBank = o.Int "ColordreamsChrBank"
          CamericaPrgBank = o.Int "CamericaPrgBank"
          Bf9096Block = o.Int "Bf9096Block"
          Bf9096Page = o.Int "Bf9096Page"
          Mmc2PrgBank = o.Int "Mmc2PrgBank"
          Mmc2MirrorInt = o.Int "Mmc2MirrorInt"
          Mmc4PrgBank = o.Int "Mmc4PrgBank"
          Mmc4MirrorInt = o.Int "Mmc4MirrorInt"
          ChrLatch = o.Record("ChrLatch", readMmc2Latch)
          VrcMapper = o.Int "VrcMapper"
          VrcPrgLow = o.Int "VrcPrgLow"
          VrcPrgHigh = o.Int "VrcPrgHigh"
          VrcChr = o.Ints "VrcChr"
          VrcMirrorInt = o.Int "VrcMirrorInt"
          VrcPrgSwap = o.Bool "VrcPrgSwap"
          VrcWramEnable = o.Bool "VrcWramEnable"
          Vrc6Mapper = o.Int "Vrc6Mapper"
          Vrc6Prg16 = o.Int "Vrc6Prg16"
          Vrc6Prg8 = o.Int "Vrc6Prg8"
          Vrc6Chr = o.Ints "Vrc6Chr"
          Vrc6MirrorInt = o.Int "Vrc6MirrorInt"
          Vrc6PrgRamEnable = o.Bool "Vrc6PrgRamEnable"
          VrcIrq = o.Record("VrcIrq", readVrcIrq)
          Vrc6Audio = o.Record("Vrc6Audio", readVrc6Audio)
          Vrc1Prg8000 = o.Int "Vrc1Prg8000"
          Vrc1PrgA000 = o.Int "Vrc1PrgA000"
          Vrc1PrgC000 = o.Int "Vrc1PrgC000"
          Vrc1Chr0 = o.Int "Vrc1Chr0"
          Vrc1Chr1 = o.Int "Vrc1Chr1"
          Vrc1MirrorInt = o.Int "Vrc1MirrorInt"
          Vrc3Prg16 = o.Int "Vrc3Prg16"
          Vrc3Irq = o.Record("Vrc3Irq", readVrc3Irq)
          BandaiPrg16 = o.Int "BandaiPrg16"
          BandaiChr = o.Ints "BandaiChr"
          BandaiMirrorInt = o.Int "BandaiMirrorInt"
          BandaiIrq = o.Record("BandaiIrq", readBandaiFcgIrq)
          BandaiEeprom = o.Record("BandaiEeprom", readSerialEeprom)
          BandaiVariant = o.Int "BandaiVariant"
          BandaiPrgRam = o.Bool "BandaiPrgRam"
          Namcot76BankSelect = o.Byte "Namcot76BankSelect"
          Namcot76Banks = o.Bytes "Namcot76Banks"
          Namcot108BankSelect = o.Byte "Namcot108BankSelect"
          Namcot108Banks = o.Bytes "Namcot108Banks"
          Namco163Chr = o.Bytes "Namco163Chr"
          Namco163Nt = o.Bytes "Namco163Nt"
          Namco163Prg = o.Bytes "Namco163Prg"
          Namco163Irq = o.Record("Namco163Irq", readNamco163Irq)
          Namco163Audio = o.Record("Namco163Audio", readNamco163Audio)
          Mmc5PrgMode = o.Int "Mmc5PrgMode"
          Mmc5ChrMode = o.Int "Mmc5ChrMode"
          Mmc5ExRamMode = o.Int "Mmc5ExRamMode"
          Mmc5PrgRamBank = o.Int "Mmc5PrgRamBank"
          Mmc5PrgBanks = o.Bytes "Mmc5PrgBanks"
          Mmc5ChrBanks = o.Ints "Mmc5ChrBanks"
          Mmc5ChrUpper = o.Int "Mmc5ChrUpper"
          Mmc5NtMapping = o.Byte "Mmc5NtMapping"
          Mmc5FillTile = o.Byte "Mmc5FillTile"
          Mmc5FillAttr = o.Byte "Mmc5FillAttr"
          Mmc5RamProtect1 = o.Byte "Mmc5RamProtect1"
          Mmc5RamProtect2 = o.Byte "Mmc5RamProtect2"
          Mmc5ExRam = o.Bytes "Mmc5ExRam"
          Mmc5MultA = o.Byte "Mmc5MultA"
          Mmc5MultB = o.Byte "Mmc5MultB"
          Mmc5Irq = o.Record("Mmc5Irq", readMmc5Irq)
          Vrc7Prg0 = o.Int "Vrc7Prg0"
          Vrc7Prg1 = o.Int "Vrc7Prg1"
          Vrc7Prg2 = o.Int "Vrc7Prg2"
          Vrc7Chr = o.Ints "Vrc7Chr"
          Vrc7MirrorInt = o.Int "Vrc7MirrorInt"
          Vrc7PrgRamEnable = o.Bool "Vrc7PrgRamEnable"
          Vrc7Audio = o.Record("Vrc7Audio", readVrc7Audio)
          JalecoPrg = o.Ints "JalecoPrg"
          JalecoChr = o.Ints "JalecoChr"
          JalecoMirrorInt = o.Int "JalecoMirrorInt"
          JalecoIrq = o.Record("JalecoIrq", readJalecoSs88006Irq)
          SunsoftCommand = o.Int "SunsoftCommand"
          SunsoftChr = o.Bytes "SunsoftChr"
          SunsoftPrg = o.Bytes "SunsoftPrg"
          SunsoftWorkRam = o.Byte "SunsoftWorkRam"
          SunsoftMirror = o.Int "SunsoftMirror"
          SunsoftIrq = o.Record("SunsoftIrq", readFme7Irq)
          SunsoftAudio = o.Record("SunsoftAudio", readFme75BAudio)
          TaitoPrg = o.Bytes "TaitoPrg"
          TaitoChr2K = o.Bytes "TaitoChr2K"
          TaitoChr1K = o.Bytes "TaitoChr1K"
          TaitoMirrorInt = o.Int "TaitoMirrorInt"
          TaitoRamPermission = o.Byte "TaitoRamPermission"
          TaitoX1017ChrMode = o.Int "TaitoX1017ChrMode"
          TaitoX1017RamPerm = o.Bytes "TaitoX1017RamPerm"
          IremPrg = o.Bytes "IremPrg"
          IremChr = o.Bytes "IremChr"
          IremMirrorInt = o.Int "IremMirrorInt"
          IremG101Mode = o.Int "IremG101Mode"
          IremIrq = o.Record("IremIrq", readIremH3001Irq)
          Sunsoft4Chr = o.Bytes "Sunsoft4Chr"
          Sunsoft4Nt = o.Bytes "Sunsoft4Nt"
          Sunsoft4PrgBank = o.Byte "Sunsoft4PrgBank"
          Sunsoft4Mirror = o.Byte "Sunsoft4Mirror"
          Sunsoft4UseChrNt = o.Bool "Sunsoft4UseChrNt"
          Sunsoft4PrgRam = o.Bool "Sunsoft4PrgRam"
          Sunsoft3Chr = o.Bytes "Sunsoft3Chr"
          Sunsoft3PrgBank = o.Byte "Sunsoft3PrgBank"
          Sunsoft3Mirror = o.Byte "Sunsoft3Mirror"
          Sunsoft3Irq = o.Record("Sunsoft3Irq", readSunsoft3Irq)
          JalecoJf17Chr = o.Int "JalecoJf17Chr"
          JalecoJf17PrgFlag = o.Bool "JalecoJf17PrgFlag"
          JalecoJf17ChrFlag = o.Bool "JalecoJf17ChrFlag"
          JalecoJf16Chr = o.Int "JalecoJf16Chr" }

    let private writePpu (w: Utf8JsonWriter) (v: SaveStateDto.PpuDto) =
        w.WriteNumber("Ctrl", int v.Ctrl)
        w.WriteNumber("Mask", int v.Mask)
        w.WriteNumber("Status", int v.Status)
        w.WriteNumber("OamAddr", int v.OamAddr)
        bytes w "Oam" v.Oam
        w.WriteNumber("V", int v.V)
        w.WriteNumber("T", int v.T)
        w.WriteNumber("X", int v.X)
        w.WriteBoolean("W", v.W)
        w.WriteNumber("ScrollX", int v.ScrollX)
        w.WriteNumber("ScrollY", int v.ScrollY)
        w.WriteNumber("FrameScrollX", int v.FrameScrollX)
        w.WriteNumber("FrameScrollY", int v.FrameScrollY)
        w.WriteNumber("FrameScrollNt", int v.FrameScrollNt)
        w.WriteNumber("ReadBuf", int v.ReadBuf)
        w.WriteNumber("Scanline", v.Scanline)
        w.WriteNumber("Cycle", v.Cycle)
        w.WriteNumber("FrameCount", v.FrameCount)
        bytes w "BgLine" v.BgLine
        w.WriteNumber("DataReadStamp", v.DataReadStamp)
        w.WriteNumber("OpenBus", int v.OpenBus)

    let private readPpu (o: Fields) : SaveStateDto.PpuDto =
        { Ctrl = o.Byte "Ctrl"
          Mask = o.Byte "Mask"
          Status = o.Byte "Status"
          OamAddr = o.Byte "OamAddr"
          Oam = o.Bytes "Oam"
          V = o.UInt16 "V"
          T = o.UInt16 "T"
          X = o.Byte "X"
          W = o.Bool "W"
          ScrollX = o.Byte "ScrollX"
          ScrollY = o.Byte "ScrollY"
          FrameScrollX = o.Byte "FrameScrollX"
          FrameScrollY = o.Byte "FrameScrollY"
          FrameScrollNt = o.Byte "FrameScrollNt"
          ReadBuf = o.Byte "ReadBuf"
          Scanline = o.Int "Scanline"
          Cycle = o.Int "Cycle"
          FrameCount = o.UInt64 "FrameCount"
          BgLine = o.Bytes "BgLine"
          DataReadStamp = o.UInt32 "DataReadStamp"
          OpenBus = o.Byte "OpenBus" }

    let private writeFrameCounter (w: Utf8JsonWriter) (v: SaveStateDto.FrameCounterDto) =
        w.WriteBoolean("Mode5Step", v.Mode5Step)
        w.WriteBoolean("IrqInhibit", v.IrqInhibit)
        w.WriteNumber("Cycle", v.Cycle)
        w.WriteNumber("ResetDelay", v.ResetDelay)

    let private readFrameCounter (o: Fields) : SaveStateDto.FrameCounterDto =
        { Mode5Step = o.Bool "Mode5Step"
          IrqInhibit = o.Bool "IrqInhibit"
          Cycle = o.Int "Cycle"
          ResetDelay = o.Int "ResetDelay" }

    let private writePulse (w: Utf8JsonWriter) (v: SaveStateDto.PulseDto) =
        w.WriteNumber("Duty", v.Duty)
        w.WriteBoolean("LengthHalt", v.LengthHalt)
        w.WriteBoolean("ConstantVolume", v.ConstantVolume)
        w.WriteNumber("Volume", v.Volume)
        w.WriteBoolean("SweepEnabled", v.SweepEnabled)
        w.WriteNumber("SweepPeriod", v.SweepPeriod)
        w.WriteBoolean("SweepNegate", v.SweepNegate)
        w.WriteNumber("SweepShift", v.SweepShift)
        w.WriteBoolean("SweepReload", v.SweepReload)
        w.WriteNumber("SweepDivider", v.SweepDivider)
        w.WriteNumber("TimerPeriod", v.TimerPeriod)
        w.WriteNumber("TimerValue", v.TimerValue)
        w.WriteNumber("DutyStep", v.DutyStep)
        w.WriteNumber("LengthCounter", v.LengthCounter)
        w.WriteBoolean("EnvelopeStart", v.EnvelopeStart)
        w.WriteNumber("EnvelopeDivider", v.EnvelopeDivider)
        w.WriteNumber("EnvelopeDecay", v.EnvelopeDecay)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteBoolean("IsPulse1", v.IsPulse1)

    let private readPulse (o: Fields) : SaveStateDto.PulseDto =
        { Duty = o.Int "Duty"
          LengthHalt = o.Bool "LengthHalt"
          ConstantVolume = o.Bool "ConstantVolume"
          Volume = o.Int "Volume"
          SweepEnabled = o.Bool "SweepEnabled"
          SweepPeriod = o.Int "SweepPeriod"
          SweepNegate = o.Bool "SweepNegate"
          SweepShift = o.Int "SweepShift"
          SweepReload = o.Bool "SweepReload"
          SweepDivider = o.Int "SweepDivider"
          TimerPeriod = o.Int "TimerPeriod"
          TimerValue = o.Int "TimerValue"
          DutyStep = o.Int "DutyStep"
          LengthCounter = o.Int "LengthCounter"
          EnvelopeStart = o.Bool "EnvelopeStart"
          EnvelopeDivider = o.Int "EnvelopeDivider"
          EnvelopeDecay = o.Int "EnvelopeDecay"
          Enabled = o.Bool "Enabled"
          IsPulse1 = o.Bool "IsPulse1" }

    let private writeTriangle (w: Utf8JsonWriter) (v: SaveStateDto.TriangleDto) =
        w.WriteBoolean("LengthHalt", v.LengthHalt)
        w.WriteNumber("LinearReloadValue", v.LinearReloadValue)
        w.WriteBoolean("LinearReload", v.LinearReload)
        w.WriteNumber("LinearCounter", v.LinearCounter)
        w.WriteNumber("TimerPeriod", v.TimerPeriod)
        w.WriteNumber("TimerValue", v.TimerValue)
        w.WriteNumber("SequenceStep", v.SequenceStep)
        w.WriteNumber("LengthCounter", v.LengthCounter)
        w.WriteBoolean("Enabled", v.Enabled)

    let private readTriangle (o: Fields) : SaveStateDto.TriangleDto =
        { LengthHalt = o.Bool "LengthHalt"
          LinearReloadValue = o.Int "LinearReloadValue"
          LinearReload = o.Bool "LinearReload"
          LinearCounter = o.Int "LinearCounter"
          TimerPeriod = o.Int "TimerPeriod"
          TimerValue = o.Int "TimerValue"
          SequenceStep = o.Int "SequenceStep"
          LengthCounter = o.Int "LengthCounter"
          Enabled = o.Bool "Enabled" }

    let private writeNoise (w: Utf8JsonWriter) (v: SaveStateDto.NoiseDto) =
        w.WriteBoolean("LengthHalt", v.LengthHalt)
        w.WriteBoolean("ConstantVolume", v.ConstantVolume)
        w.WriteNumber("Volume", v.Volume)
        w.WriteBoolean("Mode1", v.Mode1)
        w.WriteNumber("TimerPeriod", v.TimerPeriod)
        w.WriteNumber("TimerValue", v.TimerValue)
        w.WriteNumber("Shift", v.Shift)
        w.WriteNumber("LengthCounter", v.LengthCounter)
        w.WriteBoolean("EnvelopeStart", v.EnvelopeStart)
        w.WriteNumber("EnvelopeDivider", v.EnvelopeDivider)
        w.WriteNumber("EnvelopeDecay", v.EnvelopeDecay)
        w.WriteBoolean("Enabled", v.Enabled)

    let private readNoise (o: Fields) : SaveStateDto.NoiseDto =
        { LengthHalt = o.Bool "LengthHalt"
          ConstantVolume = o.Bool "ConstantVolume"
          Volume = o.Int "Volume"
          Mode1 = o.Bool "Mode1"
          TimerPeriod = o.Int "TimerPeriod"
          TimerValue = o.Int "TimerValue"
          Shift = o.Int "Shift"
          LengthCounter = o.Int "LengthCounter"
          EnvelopeStart = o.Bool "EnvelopeStart"
          EnvelopeDivider = o.Int "EnvelopeDivider"
          EnvelopeDecay = o.Int "EnvelopeDecay"
          Enabled = o.Bool "Enabled" }

    let private writeDmc (w: Utf8JsonWriter) (v: SaveStateDto.DmcDto) =
        w.WriteBoolean("IrqEnabled", v.IrqEnabled)
        w.WriteBoolean("Loop", v.Loop)
        w.WriteNumber("RatePeriod", v.RatePeriod)
        w.WriteNumber("RateValue", v.RateValue)
        w.WriteNumber("OutputLevel", v.OutputLevel)
        w.WriteNumber("SampleAddress", v.SampleAddress)
        w.WriteNumber("BytesRemaining", v.BytesRemaining)
        w.WriteNumber("StartAddress", v.StartAddress)
        w.WriteNumber("StartLength", v.StartLength)
        w.WriteNumber("SampleBuffer", v.SampleBuffer)
        w.WriteNumber("ShiftReg", v.ShiftReg)
        w.WriteNumber("BitsRemaining", v.BitsRemaining)
        w.WriteBoolean("Silence", v.Silence)
        w.WriteBoolean("Irq", v.Irq)
        w.WriteBoolean("Enabled", v.Enabled)
        w.WriteNumber("DmaDelay", v.DmaDelay)

    let private readDmc (o: Fields) : SaveStateDto.DmcDto =
        { IrqEnabled = o.Bool "IrqEnabled"
          Loop = o.Bool "Loop"
          RatePeriod = o.Int "RatePeriod"
          RateValue = o.Int "RateValue"
          OutputLevel = o.Int "OutputLevel"
          SampleAddress = o.Int "SampleAddress"
          BytesRemaining = o.Int "BytesRemaining"
          StartAddress = o.Int "StartAddress"
          StartLength = o.Int "StartLength"
          SampleBuffer = o.Int "SampleBuffer"
          ShiftReg = o.Int "ShiftReg"
          BitsRemaining = o.Int "BitsRemaining"
          Silence = o.Bool "Silence"
          Irq = o.Bool "Irq"
          Enabled = o.Bool "Enabled"
          DmaDelay = o.Int "DmaDelay" }

    let private writeApu (w: Utf8JsonWriter) (v: SaveStateDto.ApuDto) =
        record w "FrameCounter" writeFrameCounter v.FrameCounter
        record w "Pulse1" writePulse v.Pulse1
        record w "Pulse2" writePulse v.Pulse2
        record w "Triangle" writeTriangle v.Triangle
        record w "Noise" writeNoise v.Noise
        record w "Dmc" writeDmc v.Dmc
        w.WriteBoolean("EvenCycle", v.EvenCycle)
        w.WriteBoolean("FrameIrq", v.FrameIrq)
        w.WriteNumber("SampleAcc", v.SampleAcc)

    let private readApu (o: Fields) : SaveStateDto.ApuDto =
        { FrameCounter = o.Record("FrameCounter", readFrameCounter)
          Pulse1 = o.Record("Pulse1", readPulse)
          Pulse2 = o.Record("Pulse2", readPulse)
          Triangle = o.Record("Triangle", readTriangle)
          Noise = o.Record("Noise", readNoise)
          Dmc = o.Record("Dmc", readDmc)
          EvenCycle = o.Bool "EvenCycle"
          FrameIrq = o.Bool "FrameIrq"
          SampleAcc = o.Int64 "SampleAcc" }

    let private writeSaveState (w: Utf8JsonWriter) (v: SaveStateDto.SaveState) =
        w.WriteNumber("FormatVersion", v.FormatVersion)
        w.WriteString("RomHash", v.RomHash)
        w.WriteString("RomName", v.RomName)
        record w "Cpu" writeCpu v.Cpu
        bytes w "Ram" v.Ram
        bytes w "PrgRam" v.PrgRam
        record w "Ppu" writePpu v.Ppu
        bytes w "Vram" v.Vram
        bytes w "Palette" v.Palette
        bytes w "ChrRam" v.ChrRam
        ints w "ChrBanks" v.ChrBanks
        w.WriteNumber("MirrorInt", v.MirrorInt)
        w.WriteBoolean("SuppressA12", v.SuppressA12)
        record w "Mapper" writeMapper v.Mapper
        record w "Mmc3Irq" writeMmc3Irq v.Mmc3Irq
        records w "Controllers" writeControllerState v.Controllers
        record w "Apu" writeApu v.Apu
        record w "Sync" writeSync v.Sync
        bytes w "Settled" v.Settled
        w.WriteBoolean("HasSettled", v.HasSettled)
        w.WriteNumber("NmiDepth", v.NmiDepth)
        w.WriteNumber("OpenBusAge", v.OpenBusAge)
        w.WriteNumber("DataBus", int v.DataBus)
        bytes w "BgHeld" v.BgHeld
        bytes w "SprHeld" v.SprHeld
        w.WriteNumber("BgFetchV", int v.BgFetchV)
        w.WriteBoolean("FrameIrqClear", v.FrameIrqClear)
        w.WriteNumber("DmcStopPlan", v.DmcStopPlan)
        w.WriteNumber("DmcLateDma", v.DmcLateDma)
        ints w "Mmc5ChrBg" v.Mmc5ChrBg
        ints w "Mmc5Audio" v.Mmc5Audio
        ints w "Sunsoft5BWave" v.Sunsoft5BWave

    let private readSaveState (o: Fields) : SaveStateDto.SaveState =
        { FormatVersion = o.Int "FormatVersion"
          RomHash = o.String "RomHash"
          RomName = o.String "RomName"
          Cpu = o.Record("Cpu", readCpu)
          Ram = o.Bytes "Ram"
          PrgRam = o.Bytes "PrgRam"
          Ppu = o.Record("Ppu", readPpu)
          Vram = o.Bytes "Vram"
          Palette = o.Bytes "Palette"
          ChrRam = o.Bytes "ChrRam"
          ChrBanks = o.Ints "ChrBanks"
          MirrorInt = o.Int "MirrorInt"
          SuppressA12 = o.Bool "SuppressA12"
          Mapper = o.Record("Mapper", readMapper)
          Mmc3Irq = o.Record("Mmc3Irq", readMmc3Irq)
          Controllers = o.Records("Controllers", readControllerState)
          Apu = o.Record("Apu", readApu)
          Sync = o.Record("Sync", readSync)
          Settled = o.Bytes "Settled"
          HasSettled = o.Bool "HasSettled"
          NmiDepth = o.Int "NmiDepth"
          OpenBusAge = o.Int "OpenBusAge"
          DataBus = o.Byte "DataBus"
          BgHeld = o.Bytes "BgHeld"
          SprHeld = o.Bytes "SprHeld"
          BgFetchV = o.UInt16 "BgFetchV"
          FrameIrqClear = o.Bool "FrameIrqClear"
          DmcStopPlan = o.Int "DmcStopPlan"
          DmcLateDma = o.Int "DmcLateDma"
          Mmc5ChrBg = o.Ints "Mmc5ChrBg"
          Mmc5Audio = o.Ints "Mmc5Audio"
          Sunsoft5BWave = o.Ints "Sunsoft5BWave" }

    // 巻き戻しでは毎フレーム呼ばれるので、書き込み先は使い回す。
    let private scratch =
        new ThreadLocal<ArrayBufferWriter<byte>>(fun () -> ArrayBufferWriter<byte>(32 * 1024))

    let serialize (dto: SaveStateDto.SaveState) : byte[] =
        let buffer = scratch.Value
        buffer.ResetWrittenCount()
        use w = new Utf8JsonWriter(buffer, JsonWriterOptions(SkipValidation = true))
        recordValue w writeSaveState dto
        w.Flush()
        buffer.WrittenSpan.ToArray()

    let deserialize (bytes: byte[]) : SaveStateDto.SaveState option =
        use document = JsonDocument.Parse(System.ReadOnlyMemory<byte> bytes)

        if document.RootElement.ValueKind = JsonValueKind.Null then
            None
        else
            Some(Fields.Parse(document.RootElement, readSaveState))
