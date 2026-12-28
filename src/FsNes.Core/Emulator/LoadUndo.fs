module FsNes.Core.Emulator.LoadUndo

[<NoComparison; NoEquality>]
type Keep =
    { mutable Other: SaveStateDto.SaveState option }

let create () : Keep = { Other = None }

let clear (k: Keep) : unit = k.Other <- None

let canUndo (k: Keep) : bool = k.Other.IsSome

let load (k: Keep) (snapshot: unit -> SaveStateDto.SaveState) (apply: unit -> Result<'a, string>) : Result<'a, string> =
    let before = snapshot ()

    match apply () with
    | Ok x ->
        k.Other <- Some before
        Ok x
    | Error e -> Error e

let undo
    (k: Keep)
    (snapshot: unit -> SaveStateDto.SaveState)
    (restore: SaveStateDto.SaveState -> Result<'a, string>)
    : Result<'a, string> option =
    match k.Other with
    | None -> None
    | Some other ->
        let now = snapshot ()

        match restore other with
        | Ok x ->
            k.Other <- Some now
            Some(Ok x)
        | Error e -> Some(Error e)
