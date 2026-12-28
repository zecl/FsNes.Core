namespace FsNes.Core.Apu

module LengthCounter =

    let table =
        [| 10uy
           254uy
           20uy
           2uy
           40uy
           4uy
           80uy
           6uy
           160uy
           8uy
           60uy
           10uy
           14uy
           12uy
           26uy
           14uy
           12uy
           16uy
           24uy
           18uy
           48uy
           20uy
           96uy
           22uy
           192uy
           24uy
           72uy
           26uy
           16uy
           28uy
           32uy
           30uy |]

    let lookup (index: int) : byte = table.[index &&& 0x1F]

    let haltWritten (clockNext: bool) (counter: int) (before: bool) (after: bool) : int =
        if not clockNext || counter = 0 || before = after then
            counter
        elif after then
            counter - 1
        else
            counter + 1

    let reloadWritten (clockNext: bool) (counter: int) (halt: bool) (value: byte) : int =
        let loaded = int (lookup (int (value >>> 3)))

        if not clockNext then loaded
        elif counter > 0 then counter
        elif halt then loaded
        else loaded + 1
