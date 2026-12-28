namespace FsNes.Core.Mapper

type SerialEepromChip =
    | X24C01
    | C24C02

type SerialEepromFull =
    { Memory: byte[]
      Phase: int
      PhaseAfterAck: int
      Shift: int
      BitCount: int
      Address: int
      WritePointer: int
      PendingAddresses: int[]
      PendingValues: byte[]
      MasterAcked: bool
      DriveLow: bool
      PrevScl: int
      PrevSda: int }

module private SerialEepromPhase =
    [<Literal>]
    let Idle = 0

    [<Literal>]
    let ReceivingControl = 1

    [<Literal>]
    let ReceivingWordAddress = 2

    [<Literal>]
    let ReceivingData = 3

    [<Literal>]
    let Acknowledging = 4

    [<Literal>]
    let Sending = 5

    [<Literal>]
    let AwaitingMasterAck = 6

type SerialEeprom(chip: SerialEepromChip) =
    let size =
        match chip with
        | X24C01 -> 128
        | C24C02 -> 256

    let pageSize =
        match chip with
        | X24C01 -> 4
        | C24C02 -> 16

    let mutable memory = Array.create size 0xFFuy
    let mutable phase = SerialEepromPhase.Idle
    let mutable phaseAfterAck = SerialEepromPhase.Idle
    let mutable shift = 0
    let mutable bitCount = 0
    let mutable address = 0
    let mutable writePointer = 0
    let pending = System.Collections.Generic.List<struct (int * byte)>()
    let mutable masterAcked = false
    let mutable driveLow = false
    let mutable prevScl = 1
    let mutable prevSda = 1

    let wrap a = a &&& (size - 1)

    let nextInPage a =
        (a &&& ((size - 1) ^^^ (pageSize - 1))) ||| ((a + 1) &&& (pageSize - 1))

    let start () =
        pending.Clear()
        phase <- SerialEepromPhase.ReceivingControl
        shift <- 0
        bitCount <- 0
        driveLow <- false

    let stop () =
        let afterDataAck = phase = SerialEepromPhase.ReceivingData && bitCount <= 1

        if afterDataAck && pending.Count > 0 then
            for struct (a, v) in pending do
                memory.[a] <- v

            let struct (last, _) = pending.[pending.Count - 1]
            address <- wrap (last + 1)

        pending.Clear()
        phase <- SerialEepromPhase.Idle
        driveLow <- false

    let acknowledge next =
        phaseAfterAck <- next
        phase <- SerialEepromPhase.Acknowledging
        driveLow <- true

    let byteReceived () =
        match phase with
        | SerialEepromPhase.ReceivingControl ->
            let read = shift &&& 1 = 1

            match chip with
            | X24C01 ->
                address <- shift >>> 1
                writePointer <- address

                acknowledge (
                    if read then
                        SerialEepromPhase.Sending
                    else
                        SerialEepromPhase.ReceivingData
                )
            | C24C02 when shift >>> 4 = 0b1010 ->
                acknowledge (
                    if read then
                        SerialEepromPhase.Sending
                    else
                        SerialEepromPhase.ReceivingWordAddress
                )
            | C24C02 -> phase <- SerialEepromPhase.Idle
        | SerialEepromPhase.ReceivingWordAddress ->
            address <- wrap shift
            writePointer <- address
            acknowledge SerialEepromPhase.ReceivingData
        | _ ->
            pending.Add(struct (writePointer, byte shift))
            writePointer <- nextInPage writePointer
            acknowledge SerialEepromPhase.ReceivingData

    let driveBit () =
        driveLow <- (int memory.[address] >>> (7 - bitCount)) &&& 1 = 0
        bitCount <- bitCount + 1

    let beginSending () =
        phase <- SerialEepromPhase.Sending
        bitCount <- 0
        driveBit ()

    let isReceiving () =
        phase = SerialEepromPhase.ReceivingControl
        || phase = SerialEepromPhase.ReceivingWordAddress
        || phase = SerialEepromPhase.ReceivingData

    let risingEdge sda =
        if isReceiving () then
            shift <- ((shift <<< 1) ||| sda) &&& 0xFF
            bitCount <- bitCount + 1
        elif phase = SerialEepromPhase.AwaitingMasterAck then
            masterAcked <- sda = 0

    let fallingEdge () =
        if isReceiving () then
            if bitCount = 8 then
                byteReceived ()
        elif phase = SerialEepromPhase.Acknowledging then
            driveLow <- false
            shift <- 0
            bitCount <- 0

            if phaseAfterAck = SerialEepromPhase.Sending then
                beginSending ()
            else
                phase <- phaseAfterAck
        elif phase = SerialEepromPhase.Sending then
            if bitCount < 8 then
                driveBit ()
            else
                driveLow <- false
                address <- wrap (address + 1)
                phase <- SerialEepromPhase.AwaitingMasterAck
        elif phase = SerialEepromPhase.AwaitingMasterAck then
            if masterAcked then
                beginSending ()
            else
                phase <- SerialEepromPhase.Idle

    member _.Chip = chip

    member _.Write(scl: int, sda: int) =
        if prevScl = 1 && scl = 1 && prevSda = 1 && sda = 0 then
            start ()
        elif prevScl = 1 && scl = 1 && prevSda = 0 && sda = 1 then
            stop ()
        elif prevScl = 0 && scl = 1 then
            risingEdge sda
        elif prevScl = 1 && scl = 0 then
            fallingEdge ()

        prevScl <- scl
        prevSda <- sda

    member _.Read() : int = if driveLow then 0 else 1

    member _.SnapshotMemory() : byte[] = Array.copy memory

    member _.LoadMemory(src: byte[]) =
        Array.blit src 0 memory 0 (min src.Length size)

    member _.FullSnapshot() : SerialEepromFull =
        { Memory = Array.copy memory
          Phase = phase
          PhaseAfterAck = phaseAfterAck
          Shift = shift
          BitCount = bitCount
          Address = address
          WritePointer = writePointer
          PendingAddresses = [| for struct (a, _) in pending -> a |]
          PendingValues = [| for struct (_, v) in pending -> v |]
          MasterAcked = masterAcked
          DriveLow = driveLow
          PrevScl = prevScl
          PrevSda = prevSda }

    member _.Restore(f: SerialEepromFull) =
        let m = Array.create size 0xFFuy
        Array.blit f.Memory 0 m 0 (min f.Memory.Length size)
        memory <- m
        phase <- f.Phase
        phaseAfterAck <- f.PhaseAfterAck
        shift <- f.Shift &&& 0xFF
        bitCount <- f.BitCount
        address <- wrap f.Address
        writePointer <- wrap f.WritePointer
        pending.Clear()

        for i in 0 .. (min f.PendingAddresses.Length f.PendingValues.Length) - 1 do
            pending.Add(struct (wrap f.PendingAddresses.[i], f.PendingValues.[i]))

        masterAcked <- f.MasterAcked
        driveLow <- f.DriveLow
        prevScl <- f.PrevScl
        prevSda <- f.PrevSda
