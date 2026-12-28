namespace FsNes.Core.Bus

type BusAccess =
    | Read
    | Write

[<Sealed; AllowNullLiteral>]
type BusTap() =
    let mutable watching = false
    let mutable marks: byte[] = Array.zeroCreate 65536

    let mutable counting = false
    let mutable active = false
    let mutable reads: int[] = [||]
    let mutable writes: int[] = [||]

    let fold (address: uint16) =
        if address < 0x2000us then
            int (address &&& 0x7FFus)
        else
            int address

    let mutable onAccess: BusAccess -> uint16 -> byte -> byte -> unit =
        fun _ _ _ _ -> ()

    let mutable tracingDma = false

    let mutable dmaTrace: BusAccess -> uint16 -> byte -> unit = fun _ _ _ -> ()

    member _.Active = active

    member _.TracingDma = tracingDma

    member _.TraceDma(callback: BusAccess -> uint16 -> byte -> unit) =
        dmaTrace <- callback
        tracingDma <- true

    member _.Dma(kind: BusAccess, address: uint16, value: byte) = dmaTrace kind address value

    member _.WantsRead(address: uint16) =
        watching && marks.[int address] &&& 1uy <> 0uy

    member _.WantsWrite(address: uint16) =
        watching && marks.[int address] &&& 2uy <> 0uy

    member _.Set(addressMarks: byte[], callback: BusAccess -> uint16 -> byte -> byte -> unit) =
        marks <- addressMarks
        onAccess <- callback
        watching <- true
        active <- true

    member _.Clear() =
        watching <- false
        active <- counting
        onAccess <- fun _ _ _ _ -> ()

    member _.Counting
        with get () = counting
        and set (on: bool) =
            if on && reads.Length = 0 then
                reads <- Array.zeroCreate 65536
                writes <- Array.zeroCreate 65536

            counting <- on
            active <- watching || on

    member _.CountRead(address: uint16) =
        if counting then
            let i = fold address
            reads.[i] <- reads.[i] + 1

    member _.CountWrite(address: uint16) =
        if counting then
            let i = fold address
            writes.[i] <- writes.[i] + 1

    member _.Reads = reads

    member _.Writes = writes

    member _.ResetCounts() =
        Array.fill reads 0 reads.Length 0
        Array.fill writes 0 writes.Length 0

    member _.Fire(kind: BusAccess, address: uint16, value: byte, old: byte) = onAccess kind address value old
