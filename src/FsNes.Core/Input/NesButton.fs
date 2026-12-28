namespace FsNes.Core.Input

type NesButton =
    | A
    | B
    | Select
    | Start
    | Up
    | Down
    | Left
    | Right

module NesButton =
    let bit =
        function
        | A -> 0
        | B -> 1
        | Select -> 2
        | Start -> 3
        | Up -> 4
        | Down -> 5
        | Left -> 6
        | Right -> 7

module InputMapper =
    let readPolled (map: ('K * NesButton) list) (isDown: 'K -> bool) : byte =
        map
        |> List.fold (fun acc (k, b) -> if isDown k then acc ||| (1uy <<< NesButton.bit b) else acc) 0uy

    let bitOf (map: ('K * NesButton) list) (k: 'K) : int option =
        map
        |> List.tryPick (fun (kk, b) -> if kk = k then Some(NesButton.bit b) else None)

    let route (port: int) (buttons: byte) : byte * byte =
        if port = 1 then 0uy, buttons else buttons, 0uy

    let switchPort (port: int) (wasHeld: bool) (held: bool) : int =
        if held && not wasHeld then 1 - port else port

module Turbo =
    let halfPeriod (perSecond: int) : int = if perSecond >= 30 then 1 else 2

    let pressedAt (half: int) (n: int) : bool = (n / half) % 2 = 0

    [<NoComparison; NoEquality>]
    type State = { mutable A: int; mutable B: int }

    let create () : State = { A = -1; B = -1 }

    let step (s: State) (half: int) (turboA: bool) (turboB: bool) (buttons: byte) : byte =
        s.A <- if turboA then s.A + 1 else -1
        s.B <- if turboB then s.B + 1 else -1

        let add (count: int) (b: NesButton) (acc: byte) =
            if count >= 0 && pressedAt half count then
                acc ||| (1uy <<< NesButton.bit b)
            else
                acc

        buttons |> add s.A A |> add s.B B
