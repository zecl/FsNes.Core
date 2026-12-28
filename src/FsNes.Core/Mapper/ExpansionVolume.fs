namespace FsNes.Core.Mapper

module ExpansionVolume =

    [<Literal>]
    let Unit = 0.00001

    [<Literal>]
    let Vrc6 = 996

    [<Literal>]
    let Vrc7 = 1497

    [<Literal>]
    let Sunsoft5B = 204

    [<Literal>]
    let Mmc5Pulse = 996

    [<Literal>]
    let Mmc5Pcm = 452

    let namco163 (submapper: int option) : int =
        match submapper with
        | Some 1
        | Some 2 -> 0
        | Some 3 -> 264
        | Some 4 -> 444
        | _ -> 575
