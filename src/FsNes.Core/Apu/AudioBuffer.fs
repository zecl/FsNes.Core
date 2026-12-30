namespace FsNes.Core.Apu

open FsNes.Core

module AudioBuffer =

    [<Literal>]
    let Capacity = 8192

    let push (buffer: int16[]) (write: int) (count: int) (sample: int16) : int * int =
        FastArray.setUnchecked write sample buffer
        let write' = (write + 1) % Capacity
        let count' = if count >= Capacity then Capacity else count + 1
        (write', count')

    let drain (buffer: int16[]) (write: int) (count: int) : int16[] =
        let result = Array.zeroCreate<int16> count
        let start = (write - count + Capacity) % Capacity

        let head = min count (Capacity - start)
        System.Array.Copy(buffer, start, result, 0, head)
        System.Array.Copy(buffer, 0, result, head, count - head)
        result

    let tail (buffer: int16[]) (write: int) (n: int) : int16[] =
        let n = max 0 (min Capacity n)
        let result = Array.zeroCreate<int16> n
        let start = (write - n + Capacity) % Capacity

        for i in 0 .. n - 1 do
            result.[i] <- buffer.[(start + i) % Capacity]

        result
